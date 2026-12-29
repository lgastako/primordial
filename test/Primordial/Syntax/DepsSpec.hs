{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.Syntax.DepsSpec
  ( spec_deps
  ) where

import Primordial.Prelude

import Test.Hspec ( Spec
                  , describe
                  , it
                  , shouldBe
                  )

import qualified Data.Set as Set

import Primordial.Syntax.AST     ( Decl( DFun )
                                 , Module( Module )
                                 , unName
                                 )
import Primordial.Syntax.Deps    ( BindGroup( BindGroup )
                                 , bindingGroups
                                 , freeVars
                                 )
import Primordial.Syntax.Fixity  ( defaultFixities
                                 , resolveExpr
                                 )
import Primordial.Syntax.Helpers ( programOf )
import Primordial.Syntax.Parser  ( parseExpr )

import Text.Megaparsec ( errorBundlePretty )

-- | The binding groups of a module: the (sorted) names in each, and whether
-- the group is recursive.
groupsOf :: Text -> Either Text [([Text], Bool)]
groupsOf src = do
  Module _ _ ds <- programOf src
  pure [ (sort [ unName n | DFun _ n _ <- gds ], r) | BindGroup gds r <- bindingGroups ds ]

freeVarsOf :: Text -> Either Text [Text]
freeVarsOf src = do
  e  <- first (cs . errorBundlePretty) (parseExpr "<test>" src)
  e' <- first show (resolveExpr defaultFixities e)
  pure (map unName (Set.toList (freeVars e')))

spec_deps :: Spec
spec_deps = do
  describe "binding groups" $ do
    it "puts a binding after the bindings it uses" $
      groupsOf "a = b\nb = c\nc = 1\n" `shouldBe`
        Right [(["c"], False), (["b"], False), (["a"], False)]
    it "marks a self-recursive binding as recursive" $
      groupsOf "f n = f n\n" `shouldBe` Right [(["f"], True)]
    it "groups mutually recursive bindings, before their users" $
      groupsOf "main = isEven 1\nisEven n = isOdd n\nisOdd n = isEven n\n" `shouldBe`
        Right [(["isEven", "isOdd"], True), (["main"], False)]
    it "keeps unrelated bindings in separate groups" $
      fmap length (groupsOf "a = 1\nb = 2\nc = 3\n") `shouldBe` Right 3
    it "counts a use inside a where block or a guard" $ do
      -- f uses g in a guard and h in a where block, so it comes last.
      let groups = groupsOf "f x\n  | g x = 1\n  where\n    y = h\nh = 2\ng _ = True\n"
      fmap (lastMay . map fst) groups `shouldBe` Right (Just ["f"])
      fmap (sort . map fst) groups `shouldBe` Right [["f"], ["g"], ["h"]]
    it "ignores references to bindings that have a type signature" $
      -- f is signed, so g's use of it is no dependency, and the pair isn't a cycle.
      groupsOf "f : Int\nf = g\ng = f\n" `shouldBe`
        Right [(["g"], False), (["f"], False)]
    it "does not count a self-reference to a signed binding as recursion" $
      groupsOf "f : Int -> Int\nf n = f n\n" `shouldBe` Right [(["f"], False)]
    it "does not count a shadowed name as a dependency" $
      fmap sort (groupsOf "f = 1\ng f = f\nh = let f = 2 in f\nk = \\f -> f\nm = case 1 of f -> f\n")
        `shouldBe` Right [(["f"], False), (["g"], False), (["h"], False), (["k"], False), (["m"], False)]
    it "does not count a name shadowed by a where binding as a dependency" $
      fmap sort (groupsOf "f = 1\ng = f\n  where\n    f = 2\n") `shouldBe`
        Right [(["f"], False), (["g"], False)]
    it "counts an operator as a dependency" $
      groupsOf "(+++) a b = a\nf = 1 +++ 2\n" `shouldBe`
        Right [(["+++"], False), (["f"], False)]
  describe "free variables" $ do
    it "includes variables and operators" $
      freeVarsOf "x + f y" `shouldBe` Right ["+", "f", "x", "y"]
    it "excludes constructors" $
      freeVarsOf "Just x" `shouldBe` Right ["x"]
    it "excludes variables bound by a lambda" $
      freeVarsOf "\\x (Just y) -> x + y + z" `shouldBe` Right ["+", "z"]
    it "excludes let bindings, which are recursive" $
      freeVarsOf "let f = g f\n    h = 1\nin f h i" `shouldBe` Right ["g", "i"]
    it "excludes case alternatives' variables" $
      freeVarsOf "case x of\n  Just y | y > z -> y\n  _ -> w" `shouldBe`
        Right [">", "w", "x", "z"]
    it "excludes where bindings, which scope over the guards" $
      freeVarsOf "case x of\n  y | p -> q\n    | r -> s\n    where\n      p = y\n      q = t\n"
        `shouldBe` Right ["r", "s", "t", "x"]
    it "looks inside annotations, tuples and lists" $
      freeVarsOf "([a], (b, c) : T)" `shouldBe` Right ["a", "b", "c"]
    it "excludes backticked constructors" $
      freeVarsOf "a `Cons` b" `shouldBe` Right ["a", "b"]
