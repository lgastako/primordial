{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.TypecheckSpec
  ( prop_totalOnGeneratedModules
  , spec_typecheck
  ) where

import Primordial.Prelude hiding ( TypeError )

import Test.Hspec      ( Spec
                       , describe
                       , it
                       , shouldBe
                       , shouldSatisfy
                       )
import Test.QuickCheck ( Property
                       , forAll
                       )

import qualified Data.Map.Strict as Map
import qualified Data.Text       as T

import Primordial.Syntax.AST     ( Name( Name ) )
import Primordial.Syntax.Gen     ( genModule )
import Primordial.Syntax.Helpers ( programOf )
import Primordial.Syntax.Scope   ( ScopeError( ScopeError )
                                 , builtinScope
                                 , checkModule
                                 )
import Primordial.Typecheck      ( TypeError( TypeError )
                                 , renderScheme
                                 , renderTypeErrors
                                 , typeCheck
                                 )

-- | The inferred type of a top-level name, or the messages of the errors:
-- parse and scope errors are shown too, so they can't go unnoticed.
typeIn :: Text -> Text -> Either [Text] Text
typeIn name src = do
  types <- typesOf src
  maybe (Left ["no such binding: " <> name]) Right (lookupName types)
  where
    lookupName = map snd . find ((== name) . fst)

-- | Every top-level name with its inferred type.
typesOf :: Text -> Either [Text] [(Text, Text)]
typesOf src = case programOf src of
  Left err -> Left ["PARSE ERROR: " <> err]
  Right m -> case checkModule builtinScope m of
    errs@(_ : _) -> Left [ "SCOPE ERROR: " <> msg | ScopeError _ msg <- errs ]
    []           -> case typeCheck m of
      Left errs -> Left [ msg | TypeError _ msg <- errs ]
      Right ts  -> Right [ (n, renderScheme s) | (Name n, s) <- Map.toList ts ]

-- | Whether the type errors of a module include one starting with the text.
failsWith :: Text -> Text -> Bool
failsWith msg src = case typesOf src of
  Left errs -> any (msg `T.isPrefixOf`) errs
  Right _   -> False

-- | The checker handles every form of syntax: it neither crashes nor loops.
prop_totalOnGeneratedModules :: Property
prop_totalOnGeneratedModules = forAll genModule $ \m -> case typeCheck m of
  Left errs -> T.length (renderTypeErrors "<generated>" errs) >= 0
  Right ts  -> Map.size ts >= 0

spec_typecheck :: Spec
spec_typecheck = do
  describe "inference" $ do
    it "infers literals" $ do
      typeIn "a" "a = 1\n" `shouldBe` Right "Int"
      typeIn "a" "a = 'c'\n" `shouldBe` Right "Char"
      typeIn "a" "a = \"s\"\n" `shouldBe` Right "String"
    it "infers the identity function" $
      typeIn "f" "f x = x\n" `shouldBe` Right "forall a. a -> a"
    it "infers a constant function" $
      typeIn "f" "f x y = x\n" `shouldBe` Right "forall a b. a -> b -> a"
    it "infers composition" $
      typeIn "f" "f g h x = g (h x)\n"
        `shouldBe` Right "forall a b c. (a -> b) -> (c -> a) -> c -> b"
    it "infers arithmetic" $
      typeIn "f" "f x = x * 2 + 1\n" `shouldBe` Right "Int -> Int"
    it "infers negation" $
      typeIn "f" "f x = - x\n" `shouldBe` Right "Int -> Int"
    it "infers comparisons at any type" $
      typeIn "f" "f x y = x < y\n" `shouldBe` Right "forall a. a -> a -> Bool"
    it "infers tuples and the unit" $ do
      typeIn "f" "f x = (x, 'c', ())\n" `shouldBe` Right "forall a. a -> (a, Char, ())"
      typeIn "f" "f (a, b) = (b, a)\n" `shouldBe` Right "forall a b. (a, b) -> (b, a)"
    it "infers lists" $ do
      typeIn "f" "f x = [x, x]\n" `shouldBe` Right "forall a. a -> [a]"
      typeIn "f" "f x xs = x :: xs\n" `shouldBe` Right "forall a. a -> [a] -> [a]"
      typeIn "f" "f xs = case xs of\n  [] -> 0\n  _ :: rest -> 1\n"
        `shouldBe` Right "forall a. [a] -> Int"
    it "infers if, with a Bool condition" $
      typeIn "f" "f b = if b then 1 else 2\n" `shouldBe` Right "Bool -> Int"
    it "infers guards, where bindings and otherwise" $
      typeIn "f" "f n\n  | n < 0 = \"neg\"\n  | otherwise = g big\n  where\n    big = n > 100\n    g b = if b then \"big\" else \"small\"\n"
        `shouldBe` Right "Int -> String"
    it "infers an operator section written as a lambda" $
      typeIn "f" "f = \\x -> x + 1\n" `shouldBe` Right "Int -> Int"
    it "infers user operators and backticks" $ do
      typeIn "f" "infixr 5 +++\n(+++) : [a] -> [a] -> [a]\nxs +++ ys = xs ++ ys\nf = [1] +++ [2]\n"
        `shouldBe` Right "[Int]"
      typeIn "f" "f = 7 `div` 2\n" `shouldBe` Right "Int"

  describe "let-polymorphism" $ do
    it "generalises let bindings" $
      typeIn "f" "f = let i x = x in (i 1, i \"s\")\n" `shouldBe` Right "(Int, String)"
    it "generalises where bindings" $
      typeIn "f" "f = (i 1, i 'c')\n  where\n    i x = x\n" `shouldBe` Right "(Int, Char)"
    it "generalises top-level bindings" $
      typeIn "f" "i x = x\nf = (i 1, i 'c')\n" `shouldBe` Right "(Int, Char)"
    it "does not generalise lambda-bound variables" $
      failsWith "type mismatch" "f = \\x -> (x 1, x \"s\")\n" `shouldBe` True
    it "does not generalise variables free in the environment" $
      failsWith "type mismatch" "f y = let g x = y in (g 1 + 1, g 1 ++ [1])\n" `shouldBe` True
    it "treats mutually recursive bindings as one group" $
      typeIn "even'" "even' n = if n == 0 then True else odd' (n - 1)\nodd' n = if n == 0 then False else even' (n - 1)\n"
        `shouldBe` Right "Int -> Bool"
    it "infers recursive functions" $
      typeIn "len" "len xs = case xs of\n  [] -> 0\n  _ :: t -> 1 + len t\n"
        `shouldBe` Right "forall a. [a] -> Int"

  describe "data types" $ do
    it "gives constructors their types" $ do
      typeIn "f" "data Maybe a = Nothing | Just a\nf = Just\n"
        `shouldBe` Right "forall a. a -> Maybe a"
      typeIn "f" "data P a b = P a b\nf = P 1\n" `shouldBe` Right "forall a. a -> P Int a"
    it "checks constructor patterns" $
      typeIn "f" "data Maybe a = Nothing | Just a\nf m = case m of\n  Nothing -> 0\n  Just x -> x\n"
        `shouldBe` Right "Maybe Int -> Int"
    it "handles recursive and parameterised types" $
      typeIn "len" "data List a = Nil | Cons a (List a)\nlen xs = case xs of\n  Nil -> 0\n  Cons _ r -> 1 + len r\n"
        `shouldBe` Right "forall a. List a -> Int"
    it "handles mutually recursive types" $
      typeIn "f" "data A = A B | Z\ndata B = B A\nf = A (B Z)\n" `shouldBe` Right "A"
    it "expands type synonyms" $ do
      typeIn "f" "type Pair a b = (a, b)\nf : Pair Int Char\nf = (1, 'c')\n"
        `shouldBe` Right "(Int, Char)"
      typeIn "f" "type Id a = a\ntype Fn a = Id a -> Id a\nf : Fn Int\nf x = x\n"
        `shouldBe` Right "Int -> Int"
    it "rejects constructors with the wrong field types" $
      failsWith "type mismatch" "data P = P Int\nf = P 'c'\n" `shouldBe` True
    it "rejects types applied to the wrong number of arguments" $ do
      failsWith "type 'Maybe' takes 1 argument" "data Maybe a = Nothing | Just a\nf : Maybe\nf = Nothing\n"
        `shouldBe` True
      failsWith "type 'Int' takes 0 arguments" "f : Int Int\nf = 1\n" `shouldBe` True
      failsWith "type 'P' takes 2 arguments" "type P a b = (a, b)\nf : P Int\nf = (1, 2)\n"
        `shouldBe` True

  describe "signatures and annotations" $ do
    it "uses a signature as the binding's type" $
      typeIn "f" "f : Int -> Int\nf x = x\n" `shouldBe` Right "Int -> Int"
    it "accepts a signature that is less general than the inferred type" $
      typeIn "f" "f : Int -> Int\nf x = x\n" `shouldBe` Right "Int -> Int"
    it "keeps the names of a signature's variables" $
      typeIn "f" "f : b -> a -> b\nf x y = x\n" `shouldBe` Right "forall b a. b -> a -> b"
    it "rejects a binding less general than its signature" $ do
      failsWith "type mismatch" "f : a -> a\nf x = 1\n" `shouldBe` True
      failsWith "type mismatch" "f : a -> b -> a\nf x y = y\n" `shouldBe` True
    it "rejects a signature that disagrees with the binding" $
      failsWith "type mismatch" "f : Int -> Bool\nf x = x\n" `shouldBe` True
    it "allows polymorphic recursion when there is a signature" $
      typeIn "f" "data N a = Leaf a | Nest (N [a])\nf : N a -> Int\nf n = case n of\n  Leaf _ -> 0\n  Nest m -> 1 + f m\n"
        `shouldBe` Right "forall a. N a -> Int"
    it "lets a signed binding be used before it is defined, at its declared type" $
      typeIn "g" "f : a -> a\nf x = x\ng = (f 1, f 'c')\n" `shouldBe` Right "(Int, Char)"
    it "checks signed bindings in let and where" $ do
      typeIn "f" "f = let i : a -> a\n        i x = x\n    in (i 1, i 'c')\n" `shouldBe` Right "(Int, Char)"
      failsWith "type mismatch" "f = let i : a -> a\n        i x = 1\n    in i\n" `shouldBe` True
    it "stops a signature's variable from escaping" $
      failsWith "the type variable 'a' would escape" "f x = let g : a -> a\n          g y = x\n      in g\n"
        `shouldBe` True
    it "checks annotations" $ do
      typeIn "f" "f = (1 : Int)\n" `shouldBe` Right "Int"
      typeIn "f" "f = ((\\x -> x) : a -> a) 1\n" `shouldBe` Right "Int"
      failsWith "type mismatch" "f = (1 : Bool)\n" `shouldBe` True
      failsWith "type mismatch" "f = (1 : a)\n" `shouldBe` True
    it "stops an annotation's variable from escaping" $
      failsWith "the type variable 'a' would escape" "f x = (x : a)\n" `shouldBe` True

  describe "type errors" $ do
    it "reports a mismatched argument at the argument" $
      case typeCheckMessages "f = 1 + 'c'\n" of
        [m] -> m `shouldBe` "t.prim:1:9: error:\n  type mismatch\n    expected: Int\n    actual:   Char\n"
        ms  -> ms `shouldBe` []
    it "reports applying a non-function" $
      failsWith "type mismatch" "f = 1 2\n" `shouldBe` True
    it "reports a non-Bool condition" $
      failsWith "type mismatch" "f = if 1 then 2 else 3\n" `shouldBe` True
    it "reports branches that disagree" $ do
      failsWith "type mismatch" "f b = if b then 1 else 'c'\n" `shouldBe` True
      failsWith "type mismatch" "f x = case x of\n  1 -> 'a'\n  _ -> \"b\"\n" `shouldBe` True
      failsWith "type mismatch" "f x\n  | x < 1 = 'a'\n  | otherwise = \"b\"\n" `shouldBe` True
    it "reports a pattern that doesn't fit the scrutinee" $
      failsWith "type mismatch" "f x = case x + 1 of\n  'c' -> 1\n  _ -> 2\n" `shouldBe` True
    it "reports an infinite type" $
      failsWith "occurs check" "f x = x x\n" `shouldBe` True
    it "reports a non-Bool guard" $
      failsWith "type mismatch" "f x\n  | x + 1 = 1\n  | otherwise = 2\n" `shouldBe` True
    it "reports every broken binding, and nothing that follows from them" $ do
      let msgs = typeCheckMessages "a = 1 + 'c'\nb = a + 1\nc = if 1 then 2 else 3\n"
      length msgs `shouldBe` 2
    it "reports errors in source order" $
      map (T.takeWhile (/= '\n')) (typeCheckMessages "b = 1 + 'c'\na = if 1 then 2 else 3\n")
        `shouldBe` ["t.prim:1:9: error:", "t.prim:2:8: error:"]
    it "gives broken bindings a type that fits anywhere" $
      typeIn "g" "f = 1 + 'c'\ng = (f + 1, f ++ [1])\n" `shouldBe` Left ["type mismatch\n  expected: Int\n  actual:   Char"]

  describe "the example program" $ do
    it "type checks" $ do
      src <- readFile "examples/basics.prim"
      typeIn "main" src `shouldBe` Right "Int"
      typeIn "length" src `shouldBe` Right "forall a. List a -> Int"
      typeIn "classify" src `shouldBe` Right "Int -> String"
      typesOf src `shouldSatisfy` isRight

-- | The rendered errors of a module, as the command line shows them.
typeCheckMessages :: Text -> [Text]
typeCheckMessages src = case programOf src of
  Left err -> [err]
  Right m  -> case typeCheck m of
    Left errs -> [ renderTypeErrors "t.prim" [e] | e <- errs ]
    Right _   -> []
