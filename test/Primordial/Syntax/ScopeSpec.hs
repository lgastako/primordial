{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.Syntax.ScopeSpec
  ( prop_totalOnGeneratedModules
  , spec_scope
  ) where

import Primordial.Prelude

import Test.Hspec      ( Spec
                       , describe
                       , expectationFailure
                       , it
                       , shouldBe
                       )
import Test.QuickCheck ( Property
                       , forAll
                       )

import qualified Data.Text as T

import Primordial.Syntax.Gen     ( genModule )
import Primordial.Syntax.Helpers ( programOf )
import Primordial.Syntax.Scope   ( builtinScope
                                 , checkModule
                                 , renderScopeErrors
                                 , scopeMessage
                                 )

-- | The messages of the scope errors in a module; a parse error shows up as
-- a message too, so it can't go unnoticed.
messagesOf :: Text -> [Text]
messagesOf src = case programOf src of
  Left err -> ["PARSE ERROR: " <> err]
  Right m  -> map (scopeMessage "t") (checkModule builtinScope m)

tooLarge :: Text
tooLarge = "this number is too large for an Int, which goes up to 9223372036854775807"

-- | The checker handles every form of syntax: it neither crashes nor loops.
prop_totalOnGeneratedModules :: Property
prop_totalOnGeneratedModules = forAll genModule $ \m ->
  T.length (renderScopeErrors "<generated>" (checkModule builtinScope m)) >= 0

spec_scope :: Spec
spec_scope = do
  describe "well-scoped programs" $ do
    -- Without the prelude, its classes and a method of theirs are all that this program lacks.
    it "accepts the example program" $ do
      src <- readFile "examples/basics.prim"
      messagesOf src `shouldBe` [ "class not in scope: 'Eq'", "class not in scope: 'Show'", "class not in scope: 'Functor'", "variable not in scope: 'map'", "variable not in scope: 'map'" ]
    it "allows top-level definitions to refer to each other in any order" $
      messagesOf "f = g\ng = f\n" `shouldBe` []
    it "allows let and where bindings to be recursive" $
      messagesOf "f = let go = go in go\ng = h\n  where\n    h = k\n    k = h\n" `shouldBe` []
    it "scopes where bindings over every guard" $
      messagesOf "f x\n  | a = 1\n  | otherwise = b\n  where\n    a = x\n    b = a\n" `shouldBe` []
    it "scopes the arguments of an equation over its where bindings" $
      messagesOf "f x = y\n  where\n    y = x\n" `shouldBe` []
    it "lets inner bindings shadow outer ones" $
      messagesOf "x = 1\nf x = \\x -> let x = 2 in x\n" `shouldBe` []
    it "lets a module define its own types and values over the built-ins" $
      messagesOf "data Bool = Yes | No\notherwise = Yes\nf : Bool\nf = otherwise\n" `shouldBe` []
    it "allows forward references to types and constructors" $
      messagesOf "f = Mk\ndata T = Mk U\ndata U = U\n" `shouldBe` []

  describe "integers" $ do
    it "can be as large as an Int" $
      messagesOf "f 9223372036854775807 = 0x7fffffffffffffff\n" `shouldBe` []
    it "can't be larger, in an expression or a pattern" $
      messagesOf "f 9223372036854775808 = 99999999999999999999\n" `shouldBe` replicate 2 tooLarge
    it "can be as small as an Int, but not smaller" $ do
      messagesOf "x = -9223372036854775808\n" `shouldBe` []
      messagesOf "x = -9223372036854775809\n" `shouldBe` [tooLarge]
      messagesOf "x = 1 - 9223372036854775808\n" `shouldBe` [tooLarge]

  describe "as-patterns" $ do
    it "bind their name and those in the pattern" $
      messagesOf "f x@(y, z@_) = (x, y, z)\n" `shouldBe` []
    it "can't bind a name twice" $
      length (messagesOf "f x@(x, _) = x\n") `shouldBe` 1
    it "check the pattern" $
      messagesOf "f x@(Mk _) = x\n" `shouldBe` ["data constructor not in scope: 'Mk'"]

  describe "names that are not in scope" $ do
    it "reports a variable, with its position" $ do
      messagesOf "f = x\n" `shouldBe` ["variable not in scope: 'x'"]
      case programOf "f = x\n" of
        Right m -> renderScopeErrors "t.prim" (checkModule builtinScope m)
          `shouldBe` "t.prim:1:5: error:\n  variable not in scope: 'x'\n"
        Left err -> expectationFailure (cs err)
    it "reports an operator" $
      messagesOf "f = 1 <+> 2\n" `shouldBe` ["operator not in scope: '<+>'"]
    it "reports a backticked identifier as a variable" $
      messagesOf "f = 1 `plus` 2\n" `shouldBe` ["variable not in scope: 'plus'"]
    it "reports a data constructor in an expression" $
      messagesOf "f = Mk 1\n" `shouldBe` ["data constructor not in scope: 'Mk'"]
    it "looks into a lambda case" $ do
      messagesOf "data T = A Int | B\nf = \\case\n  A x -> x\n  B -> 1\n" `shouldBe` []
      messagesOf "data T = A Int Int | B\nf = \\case\n  A x _ -> x\n  Mk -> x\n  A y y -> z\n" `shouldBe`
        [ "data constructor not in scope: 'Mk'", "variable not in scope: 'x'", "conflicting definitions of 'y' (first at 5:5)", "variable not in scope: 'z'" ]
    it "reports a data constructor in a pattern" $
      messagesOf "f (Mk x) = x\n" `shouldBe` ["data constructor not in scope: 'Mk'"]
    it "reports a constructor operator" $
      messagesOf "f = 1 :+ 2\n" `shouldBe` ["data constructor not in scope: ':+'"]
    it "does not scope lambda arguments past the lambda" $
      messagesOf "f = (\\y -> y, y)\n" `shouldBe` ["variable not in scope: 'y'"]
    it "does not scope case alternatives' variables past the alternative" $
      messagesOf "f x = (case x of Just y -> y, y)\ndata M = Just Int\n"
        `shouldBe` ["variable not in scope: 'y'"]
    it "does not scope let bindings past the let" $
      messagesOf "f = (let a = 1 in a, a)\n" `shouldBe` ["variable not in scope: 'a'"]
    it "does not scope where bindings over other equations" $
      messagesOf "f = 1\n  where\n    a = 1\ng = a\n" `shouldBe` ["variable not in scope: 'a'"]
    it "does not scope one equation's arguments over the next" $
      messagesOf "f x = 1\nf y = x\n" `shouldBe` ["variable not in scope: 'x'"]
    it "reports every error, in source order" $
      messagesOf "f = b\ng = a\nh = c\n" `shouldBe`
        [ "variable not in scope: 'b'"
        , "variable not in scope: 'a'"
        , "variable not in scope: 'c'"
        ]

  describe "types" $ do
    it "reports an unknown type in a signature" $
      messagesOf "f : Nope\nf = 1\n" `shouldBe` ["type not in scope: 'Nope'"]
    it "reports an unknown type in an annotation" $
      messagesOf "f = (1 : Nope)\n" `shouldBe` ["type not in scope: 'Nope'"]
    it "reports an unknown type in a data declaration" $
      messagesOf "data T = Mk [Nope]\n" `shouldBe` ["type not in scope: 'Nope'"]
    it "reports an unknown type in a synonym" $
      messagesOf "type P = (Int, Nope)\n" `shouldBe` ["type not in scope: 'Nope'"]
    it "treats type variables in signatures as implicitly quantified" $
      messagesOf "f : a -> b -> a\nf x y = x\n" `shouldBe` []
    it "reports a type variable a data declaration doesn't bind" $
      messagesOf "data T a = Mk b\n" `shouldBe` ["type variable not in scope: 'b'"]
    it "reports a type variable a synonym doesn't bind" $
      messagesOf "type P a = (a, b)\n" `shouldBe` ["type variable not in scope: 'b'"]
    it "reports a type variable bound twice" $
      messagesOf "data T a a = Mk a\n" `shouldBe` ["type variable 'a' is bound more than once"]
    it "reports a type declared twice, with the first position" $
      messagesOf "data T = A\ntype T = Int\n" `shouldBe`
        ["multiple declarations of type 'T' (first at 1:1)"]
    it "reports a constructor declared twice, across declarations" $
      messagesOf "data T = A | B\ndata U = B\n" `shouldBe`
        ["multiple declarations of data constructor 'B' (first at 1:14)"]
    it "reports a cycle of type synonyms" $
      messagesOf "type A = B\ntype B = [A]\n" `shouldBe`
        ["cyclic type synonym declarations: 'A', 'B'"]
    it "reports a self-referential type synonym" $
      messagesOf "type A = (Int, A)\n" `shouldBe` ["cyclic type synonym declarations: 'A'"]
    it "allows recursive data types, and synonyms that use them" $
      messagesOf "data L = Nil | Cons Int L\ntype P = (L, L)\n" `shouldBe` []
    it "allows synonyms that refer to later synonyms" $
      messagesOf "type A = B\ntype B = Int\n" `shouldBe` []

  describe "definitions" $ do
    it "reports equations for a function that are not adjacent" $
      messagesOf "f = 1\ng = 2\nf = 3\n" `shouldBe`
        ["multiple definitions of 'f' (first at 1:1)"]
    it "reports a definition repeated in a let block" $
      messagesOf "f = let a = 1\n        b = 2\n        a = 3\n    in a\n" `shouldBe`
        ["multiple definitions of 'a' (first at 1:9)"]
    it "reports equations with different numbers of arguments" $
      messagesOf "f x = 1\nf x y = 2\n" `shouldBe`
        ["equations for 'f' have different numbers of arguments"]
    it "reports a signature given twice" $
      messagesOf "f : Int\nf : Int\nf = 1\n" `shouldBe`
        ["multiple type signatures for 'f' (first at 1:1)"]
    it "reports a signature without a binding" $
      messagesOf "f : Int\n" `shouldBe`
        ["type signature for 'f' lacks an accompanying binding"]
    it "reports a signature without a binding in a where block" $
      messagesOf "f = 1\n  where\n    g : Int\n" `shouldBe`
        ["type signature for 'g' lacks an accompanying binding"]
    it "accepts one signature for several names" $
      messagesOf "f, g : Int\nf = 1\ng = 2\n" `shouldBe` []

  describe "patterns" $ do
    it "reports a variable bound twice in one clause" $
      messagesOf "f x x = x\n" `shouldBe` ["conflicting definitions of 'x' (first at 1:3)"]
    it "reports a variable bound twice within one pattern" $
      messagesOf "f (x, [x]) = x\n" `shouldBe` ["conflicting definitions of 'x' (first at 1:4)"]
    it "reports a variable bound twice by a lambda" $
      messagesOf "f = \\x x -> x\n" `shouldBe` ["conflicting definitions of 'x' (first at 1:6)"]
    it "reports a variable bound twice in a case alternative" $
      messagesOf "f y = case y of (x, x) -> x\n" `shouldBe`
        ["conflicting definitions of 'x' (first at 1:18)"]
    it "allows the same variable in different clauses and alternatives" $
      messagesOf "f x = x\nf y = case y of\n  (x, _) -> x\n  _ -> y\n" `shouldBe` []
    it "reports too many constructor arguments" $
      messagesOf "data T = A Int\nf (A x y) = x\n" `shouldBe`
        ["constructor 'A' should have 1 argument, but has 2"]
    it "reports too few constructor arguments" $
      messagesOf "data T = A Int Int\nf (A x) = x\n" `shouldBe`
        ["constructor 'A' should have 2 arguments, but has 1"]
    it "reports a constructor that takes no arguments, given some" $
      messagesOf "f (True x) = x\n" `shouldBe`
        ["constructor 'True' should have 0 arguments, but has 1"]
    it "checks the arity of cons patterns" $
      messagesOf "f (x :: xs) = xs\n" `shouldBe` []
    it "does not check the arity of constructors used as functions" $
      messagesOf "data T = A Int Int\nf = A 1\n" `shouldBe` []

  describe "traversal" $
    it "checks every part of an expression, in source order" $
      messagesOf (T.unlines
        [ "f = if a then b else c"
        , "g = [d, (e, -f')] : [Int]"
        , "k = case l of"
        , "  A | m -> n"
        , "    where"
        , "      o = p"
        ]) `shouldBe`
          [ "variable not in scope: 'a'"
          , "variable not in scope: 'b'"
          , "variable not in scope: 'c'"
          , "variable not in scope: 'd'"
          , "variable not in scope: 'e'"
          , "variable not in scope: 'f''"
          , "variable not in scope: 'l'"
          , "data constructor not in scope: 'A'"
          , "variable not in scope: 'm'"
          , "variable not in scope: 'n'"
          , "variable not in scope: 'p'"
          ]
