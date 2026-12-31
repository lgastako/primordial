{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.Codegen.StrictnessSpec
  ( spec_strictness
  ) where

import Primordial.Prelude

import Test.Hspec ( Spec
                  , describe
                  , it
                  , shouldBe
                  )

import qualified Data.Text as T

import Primordial.SelfHosted.Run ( applied )

-- | Which parameters of a function @f@ are certain to be evaluated: what it shows, its parameters, and its body, which is Core, written
-- in the language itself.
cases :: [(Text, Text, Text, Text)]
cases =
  [ ( "demands what a primitive uses, and not what a constructor holds"
    , "[1, 2]", "(add (CLocal 1) (CInt 1))", "[True, False]" )
  , ( "demands what a primitive uses, and not what a constructor holds"
    , "[1, 2]", "(CCon 0 [CLocal 1, CLocal 2])", "[False, False]" )
  , ( "demands what both branches use, and the condition"
    , "[1, 2, 3]", "(CIf (isZero 1) (CLocal 2) (add (CLocal 2) (CLocal 3)))", "[True, True, False]" )
  , ( "demands an applied function but not its arguments"
    , "[1, 2]", "(CApp (CLocal 1) [CLocal 2])", "[True, False]" )
  , ( "does not look inside a lambda"
    , "[1]", "(CLam [2] (CLocal 1))", "[False]" )
  , ( "finds an accumulator through self-recursion"
    , "[1, 2]", "(CIf (isZero 2) (CLocal 1) (CApp (CGlobal \"f\") [add (CLocal 1) (CLocal 2), add (CLocal 2) (CInt (-1))]))", "[True, True]" )
  , ( "does not demand an argument that recursion drops"
    , "[1, 2]", "(CIf (isZero 2) (CInt 0) (CApp (CGlobal \"f\") [add (CLocal 1) (CInt 1), add (CLocal 2) (CInt (-1))]))", "[False, True]" )
  , ( "demands nothing of a partial application's arguments"
    , "[1, 2]", "(CApp (CGlobal \"f\") [add (CLocal 1) (CInt 1)])", "[False, False]" )
  , ( "demands a let binding's variables only if the binding is demanded"
    , "[1]", "(CLet 2 (add (CLocal 1) (CInt 1)) (CLocal 2))", "[True]" )
  , ( "demands a let binding's variables only if the binding is demanded"
    , "[1]", "(CLet 2 (add (CLocal 1) (CInt 1)) (CInt 0))", "[False]" )
  , ( "demands what is matched first, but not what only a later pattern matches"
    , "[1, 2]", "(CAlt (CMatch 1 (CPInt 0) (CInt 0)) (CAlt (CMatch 2 (CPInt 1) (CInt 1)) (CInt 2)))", "[True, False]" )
  , ( "demands what is used whether or not a pattern matches"
    , "[1, 2]", "(CAlt (CMatch 1 (CPInt 0) (CLocal 2)) (add (CLocal 2) (CInt 1)))", "[True, True]" )
  , ( "does not demand what is used only after a guard fails"
    , "[1, 2]", "(CAlt (CGuard (isZero 1) (CInt 0)) (CLocal 2))", "[True, False]" )
  , ( "sees through a pattern that only names its argument"
    , "[1]", "(CMatch 1 (CPBind 2) (add (CLocal 2) (CInt 1)))", "[True]" )
  , ( "sees through an as-pattern, which also demands what its pattern looks at"
    , "[1]", "(CMatch 1 (CPAs 2 CPAny) (add (CLocal 2) (CInt 1)))", "[True]" )
  , ( "sees through an as-pattern, which also demands what its pattern looks at"
    , "[1]", "(CMatch 1 (CPAs 2 CPAny) (CInt 1))", "[False]" )
  , ( "sees through an as-pattern, which also demands what its pattern looks at"
    , "[1]", "(CMatch 1 (CPAs 2 (CPCon 0 False [])) (CInt 1))", "[True]" )
  , ( "takes an error to demand everything, so it doesn't weaken the rest"
    , "[1, 2]", "(CAlt (CMatch 1 (CPInt 0) (CLocal 2)) (CError \"no match\"))", "[True, True]" )
  , ( "demands what each equation uses under a name of its own"
    , "[1, 2]", "(CAlt (CMatch 1 (CPBind 3) (CMatch 2 (CPCon 0 True []) (CLocal 3))) (CAlt (CMatch 1 (CPBind 4) (CMatch 2 (CPCon 1 True [CPBind 5, CPBind 6]) (CApp (CGlobal \"f\") [add (CLocal 4) (CApp (CGlobal \"g\") [CLocal 5]), CLocal 6]))) (CError \"no match\")))", "[True, True]" )
  , ( "demands what each equation uses under a name of its own"
    , "[1, 2]", "(CAlt (CMatch 1 (CPBind 3) (CMatch 2 (CPInt 0) (CLocal 3))) (CInt 0))", "[False, True]" )
  , ( "takes an error in one branch to demand everything, but the other branch only what it uses"
    , "[1, 2, 3]", "(CIf (isZero 1) (CError \"no match\") (CLocal 2))", "[True, True, False]" )
  ]

spec_strictness :: Spec
spec_strictness = describe "strictness analysis" $
  it "finds the parameters that are certain to be evaluated" $ do
    found <- applied ["Core", "Strictness"]
      [ "import Core (Core(..), CPat(..), Prim(..))", "import Map", "import Strictness (Signatures(..), signatures)"
      , "add : Core -> Core -> Core", "add a b = CPrim PAdd [a, b]"
      , "isZero : Int -> Core", "isZero v = CPrim PEq [CLocal v, CInt 0]"
      , "strict : [Int] -> Core -> String"
      , "strict ps body = case signatures [(\"f\", CLam ps body)] of"
      , "  Signatures globals _ -> show (Map.findWithDefault [] \"f\" globals)"
      , "all' : [String]"
      , "all' = [" <> T.intercalate ", " [ "strict " <> ps <> " " <> body | (_, ps, body, _) <- cases ] <> "]" ]
      "\\_ -> intercalate \";\" all'" [""]
    map (zip (map what cases) . T.splitOn ";" . T.concat) found `shouldBe` Right [ (what c, expected) | c@(_, _, _, expected) <- cases ]
  where
    what (shows', ps, body, _) = shows' <> ": " <> ps <> " " <> body
