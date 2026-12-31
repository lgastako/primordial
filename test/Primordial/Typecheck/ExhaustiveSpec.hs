{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.Typecheck.ExhaustiveSpec
  ( prop_totalOnGeneratedModules
  , spec_exhaustive
  ) where

import Primordial.Prelude

import Test.Hspec      ( Spec
                       , describe
                       , it
                       , shouldBe
                       )
import Test.QuickCheck ( Property
                       , forAll
                       )

import qualified Data.Text as T

import Primordial.Own            ( checkProgram
                                 , errorsIn
                                 , errorsOf
                                 )
import Primordial.Syntax.AST     ( Name( Name ) )
import Primordial.Syntax.Gen     ( genModule )
import Primordial.Typecheck      ( checkExhaustive
                                 , renderExhaustiveErrors
                                 )

-- | The messages of the errors of a program, also those of other passes, so that they can't go unnoticed.
messagesOf :: Text -> [Text]
messagesOf = either (errorsIn "t") (const []) . checkProgram "t"

-- | The check handles every form of syntax, even ill-typed or ill-scoped.
prop_totalOnGeneratedModules :: Property
prop_totalOnGeneratedModules = forAll genModule $ \m ->
  T.length (renderExhaustiveErrors "<generated>" (checkExhaustive (Name "otherwise") m)) >= 0

spec_exhaustive :: Spec
spec_exhaustive = do
  describe "exhaustive matches" $ do
    it "accepts the example program" $ do
      src <- readFile "examples/basics.prim"
      messagesOf src `shouldBe` []
    it "accepts a variable or wildcard pattern" $ do
      messagesOf "f x = x\ng _ = 1\n" `shouldBe` []
      messagesOf "f = \\x -> x\n" `shouldBe` []
    it "accepts every constructor of a type" $
      messagesOf ("f m = case m of\n  Nothing -> 0\n  Just _ -> 1\n") `shouldBe` []
    it "accepts constructors spread over equations" $
      messagesOf ("f Nothing = 0\nf (Just _) = 1\n") `shouldBe` []
    it "accepts a catch-all after some constructors" $
      messagesOf ("f m = case m of\n  Just 1 -> 0\n  _ -> 1\n") `shouldBe` []
    it "accepts nested patterns that together cover everything" $
      messagesOf ("f m = case m of\n  Nothing -> 0\n  Just Nothing -> 1\n  Just (Just _) -> 2\n")
        `shouldBe` []
    it "accepts Bool" $
      messagesOf "f b = case b of\n  True -> 1\n  False -> 0\n" `shouldBe` []
    it "accepts lists written either way" $ do
      messagesOf "f xs = case xs of\n  [] -> 0\n  _ :: _ -> 1\n" `shouldBe` []
      messagesOf "f xs = case xs of\n  [] -> 0\n  [_] -> 1\n  _ :: _ :: _ -> 2\n" `shouldBe` []
    it "accepts tuples" $ do
      messagesOf "f p = case p of\n  (a, _) -> a\n" `shouldBe` []
      messagesOf "f p = case p of\n  (True, _) -> 1\n  (_, True) -> 2\n  (False, False) -> 3\n"
        `shouldBe` []
    it "accepts several arguments that together cover everything" $
      messagesOf "f True _ = 1\nf _ True = 2\nf False False = 3\n" `shouldBe` []
    it "accepts literals with a catch-all" $
      messagesOf "f n = case n of\n  0 -> 1\n  _ -> 2\n" `shouldBe` []
    it "accepts guards that end in otherwise" $
      messagesOf "f n\n  | n < 0 = 1\n  | otherwise = 2\n" `shouldBe` []
    it "accepts guards that end in True" $
      messagesOf "f n\n  | n < 0 = 1\n  | True = 2\n" `shouldBe` []
    it "accepts guarded equations followed by an unguarded one" $
      messagesOf "f n\n  | n < 0 = 1\nf _ = 2\n" `shouldBe` []
    it "accepts guarded case alternatives followed by a catch-all" $
      messagesOf "f m = case m of\n  x | x < 0 -> 1\n  _ -> 2\n" `shouldBe` []
    it "accepts a value defined with guards that end in otherwise" $
      messagesOf "x\n  | 1 < 2 = 1\n  | otherwise = 2\n" `shouldBe` []
    it "accepts user types that shadow built-ins" $
      messagesOf "import Prelude hiding (Bool(..))\ndata Bool = Yes | No\nf b = case b of\n  Yes -> 1\n  No -> 0\n" `shouldBe` []

  describe "non-exhaustive matches" $ do
    it "reports a missing constructor, and what is missing" $
      messagesOf ("f m = case m of\n  Just _ -> 1\n")
        `shouldBe` ["non-exhaustive patterns in case expression: not matched: Nothing"]
    it "reports a missing constructor in a lambda case" $ do
      messagesOf ("f = \\case\n  Just _ -> 1\n")
        `shouldBe` ["non-exhaustive patterns in case expression: not matched: Nothing"]
      messagesOf ("f = \\case\n  Just _ -> 1\n  Nothing -> 2\n") `shouldBe` []
    it "reports a missing constructor in a function" $
      messagesOf ("f (Just _) = 1\n")
        `shouldBe` ["non-exhaustive patterns in 'f': not matched: Nothing"]
    it "takes an as-pattern for the pattern in it" $ do
      messagesOf ("f m@(Just _) = 1\n")
        `shouldBe` ["non-exhaustive patterns in 'f': not matched: Nothing"]
      messagesOf ("f m@(Just _) = 1\nf m@n = 2\n") `shouldBe` []
    it "reports missing nested cases" $
      messagesOf ("f m = case m of\n  Nothing -> 0\n  Just Nothing -> 1\n")
        `shouldBe` ["non-exhaustive patterns in case expression: not matched: Just (Just _)"]
    it "reports missing literals" $
      messagesOf "f n = case n of\n  0 -> 1\n  1 -> 2\n" `shouldBe`
        ["non-exhaustive patterns in case expression: not matched: _"]
    it "reports missing lists" $ do
      messagesOf "f xs = case xs of\n  [] -> 0\n" `shouldBe`
        ["non-exhaustive patterns in case expression: not matched: _ :: _"]
      messagesOf "f xs = case xs of\n  [] -> 0\n  [_] -> 1\n" `shouldBe`
        ["non-exhaustive patterns in case expression: not matched: _ :: _ :: _"]
    it "puts a list in parentheses where it is the first element of another" $
      messagesOf "f xs = case xs of\n  [] -> 0\n  [] :: _ -> 1\n" `shouldBe`
        ["non-exhaustive patterns in case expression: not matched: (_ :: _) :: _"]
    it "reports a missing tuple component" $
      messagesOf "f p = case p of\n  (True, _) -> 1\n" `shouldBe`
        ["non-exhaustive patterns in case expression: not matched: (False, _)"]
    it "reports a missing combination of arguments" $
      messagesOf "f True True = 1\nf False _ = 2\n" `shouldBe`
        ["non-exhaustive patterns in 'f': not matched: True False"]
    it "reports a refutable lambda pattern" $
      messagesOf ("f = \\(Just x) -> x\n") `shouldBe`
        ["non-exhaustive patterns in lambda: not matched: Nothing"]
    it "reports a refutable pattern before <- in a do block, at the pattern" $
      errorsOf "t" (either identity (const "") (checkProgram "t" "f m = do\n  (x, Just y) <- m\n  pure (x, y)\n")) `shouldBe`
        [ "t:2:3: error:\n  non-exhaustive patterns in a '<-' of a do block: not matched: (_, Nothing)\n\
          \  (give the result a name, and use 'case' to tell its forms apart)" ]
    it "reports a lambda in a do block as one" $
      messagesOf ("f m = do\n  x <- m\n  pure ((\\(Just y) -> y) x)\n") `shouldBe`
        ["non-exhaustive patterns in lambda: not matched: Nothing"]
    it "reports guards that can fall through" $
      messagesOf "f n\n  | n < 0 = 1\n" `shouldBe`
        [ "non-exhaustive patterns in 'f': not matched: _\n"
            <> "(an equation with guards only counts if its last guard is 'otherwise')" ]
    it "reports a value defined by guards that can fall through" $
      messagesOf "x\n  | 1 < 2 = 1\n" `shouldBe`
        [ "non-exhaustive patterns in 'x'\n"
            <> "(an equation with guards only counts if its last guard is 'otherwise')" ]
    it "doesn't count a guarded case alternative" $
      messagesOf ("f m = case m of\n  Nothing -> 0\n  Just x | x < 1 -> 1\n") `shouldBe`
        [ "non-exhaustive patterns in case expression: not matched: Just _\n"
            <> "(an equation with guards only counts if its last guard is 'otherwise')" ]
    it "finds matches nested in where, let and guards" $ do
      length (messagesOf "f x = y\n  where\n    y = case x of\n      True -> 1\n") `shouldBe` 1
      length (messagesOf "f x = let y = case x of\n            True -> 1\n    in y\n") `shouldBe` 1
      length (messagesOf "f x\n  | case x of\n      True -> True\n  = 1\n  | otherwise = 2\n") `shouldBe` 1
    it "reports each broken match, with its position, in source order" $
      errorsOf "t" (either identity (const "") (checkProgram "t" "f True = 1\ng False = 2\n")) `shouldBe`
        [ "t:1:1: error:\n  non-exhaustive patterns in 'f': not matched: False", "t:2:1: error:\n  non-exhaustive patterns in 'g': not matched: True" ]
