{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.Codegen.StrictnessSpec
  ( spec_strictness
  ) where

import Primordial.Prelude

import Test.Hspec ( Expectation
                  , Spec
                  , describe
                  , it
                  , shouldBe
                  )

import qualified Data.Map.Strict as Map

import Primordial.Codegen.Core       ( CPat(..)
                                     , Core(..)
                                     , Prim(..)
                                     )
import Primordial.Codegen.Strictness ( signatures )

-- | The signature found for a function @f@ of the given parameters.
sig :: [Int] -> Core -> [Bool] -> Expectation
sig ps b expected =
  Map.lookup (Left "f") (signatures [("f", CLam ps b)]) `shouldBe` Just expected

add :: Core -> Core -> Core
add a b = CPrim PAdd [a, b]

isZero :: Int -> Core
isZero v = CPrim PEq [CLocal v, CInt 0]

spec_strictness :: Spec
spec_strictness = describe "strictness analysis" $ do
  it "demands what a primitive uses, and not what a constructor holds" $ do
    sig [1, 2] (add (CLocal 1) (CInt 1)) [True, False]
    sig [1, 2] (CCon 0 [CLocal 1, CLocal 2]) [False, False]
  it "demands what both branches use, and the condition" $
    sig [1, 2, 3] (CIf (isZero 1) (CLocal 2) (add (CLocal 2) (CLocal 3))) [True, True, False]
  it "demands an applied function but not its arguments" $
    sig [1, 2] (CApp (CLocal 1) [CLocal 2]) [True, False]
  it "does not look inside a lambda" $
    sig [1] (CLam [2] (CLocal 1)) [False]
  it "finds an accumulator through self-recursion" $
    sig [1, 2] (CIf (isZero 2) (CLocal 1)
                  (CApp (CGlobal "f") [add (CLocal 1) (CLocal 2), add (CLocal 2) (CInt (-1))])) [True, True]
  it "does not demand an argument that recursion drops" $
    sig [1, 2] (CIf (isZero 2) (CInt 0)
                  (CApp (CGlobal "f") [add (CLocal 1) (CInt 1), add (CLocal 2) (CInt (-1))])) [False, True]
  it "demands nothing of a partial application's arguments" $
    sig [1, 2] (CApp (CGlobal "f") [add (CLocal 1) (CInt 1)]) [False, False]
  it "demands a let binding's variables only if the binding is demanded" $ do
    sig [1] (CLet 2 (add (CLocal 1) (CInt 1)) (CLocal 2)) [True]
    sig [1] (CLet 2 (add (CLocal 1) (CInt 1)) (CInt 0)) [False]
  describe "alternatives" $ do
    it "demands what is matched first, but not what only a later pattern matches" $
      -- f 0 _ = 0; f _ 1 = 1; f _ _ = 2
      sig [1, 2] (CAlt (CMatch 1 (CPInt 0) (CInt 0))
                    (CAlt (CMatch 2 (CPInt 1) (CInt 1)) (CInt 2))) [True, False]
    it "demands what is used whether or not a pattern matches" $
      sig [1, 2] (CAlt (CMatch 1 (CPInt 0) (CLocal 2)) (add (CLocal 2) (CInt 1))) [True, True]
    it "does not demand what is used only after a guard fails" $
      sig [1, 2] (CAlt (CGuard (isZero 1) (CInt 0)) (CLocal 2)) [True, False]
    it "sees through a pattern that only names its argument" $
      sig [1] (CMatch 1 (CPBind 2) (add (CLocal 2) (CInt 1))) [True]
    it "sees through an as-pattern, which also demands what its pattern looks at" $ do
      sig [1] (CMatch 1 (CPAs 2 CPAny) (add (CLocal 2) (CInt 1))) [True]
      sig [1] (CMatch 1 (CPAs 2 CPAny) (CInt 1)) [False]
      sig [1] (CMatch 1 (CPAs 2 (CPCon 0 False [])) (CInt 1)) [True]
    it "takes an error to demand everything, so it doesn't weaken the rest" $
      sig [1, 2] (CAlt (CMatch 1 (CPInt 0) (CLocal 2)) (CError "no match")) [True, True]
    it "demands what each equation uses under a name of its own" $ do
      -- f n [] = n; f m (x :: xs) = f (m + g x) xs
      sig [1, 2] (CAlt (CMatch 1 (CPBind 3) (CMatch 2 (CPCon 0 True []) (CLocal 3)))
                    (CAlt (CMatch 1 (CPBind 4) (CMatch 2 (CPCon 1 True [CPBind 5, CPBind 6])
                      (CApp (CGlobal "f") [add (CLocal 4) (CApp (CGlobal "g") [CLocal 5]), CLocal 6])))
                      (CError "no match"))) [True, True]
      -- f n 0 = n; f _ _ = 0
      sig [1, 2] (CAlt (CMatch 1 (CPBind 3) (CMatch 2 (CPInt 0) (CLocal 3))) (CInt 0)) [False, True]
