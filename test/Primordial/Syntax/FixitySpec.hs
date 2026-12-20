{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.Syntax.FixitySpec
  ( spec_fixity
  ) where

import Primordial.Prelude

import Test.Hspec ( Spec
                  , describe
                  , it
                  , shouldBe
                  , shouldSatisfy
                  )

import qualified Data.Text as T

import Primordial.Syntax.Helpers ( exprAs
                                 , moduleAs
                                 , patAs
                                 )

failsWith :: Text -> Either Text a -> Bool
failsWith msg = either (T.isInfixOf msg) (const False)

spec_fixity :: Spec
spec_fixity = do
  describe "default fixities" $ do
    it "gives * higher precedence than +" $
      exprAs "1 + 2 * 3" `shouldBe` Right "(1 + (2 * 3))"
    it "associates - to the left" $
      exprAs "1 - 2 - 3" `shouldBe` Right "((1 - 2) - 3)"
    it "associates :: (cons) to the right" $
      exprAs "x :: y :: zs" `shouldBe` Right "(x :: (y :: zs))"
    it "associates $ and . to the right" $
      exprAs "f . g $ h $ x" `shouldBe` Right "((f . g) $ (h $ x))"
    it "binds application tighter than any operator" $
      exprAs "f x `div` g y" `shouldBe` Right "(f x `div` g y)"
    it "treats undeclared operators as infixl 9" $
      exprAs "a <+> b * c" `shouldBe` Right "((a <+> b) * c)"
    it "rejects chained non-associative operators" $
      exprAs "a == b == c" `shouldSatisfy` failsWith "cannot mix '==' and '=='"
    it "rejects mixing operators of equal precedence and opposite associativity" $
      moduleAs "infixr 6 +>\nx = a + b +> c\n" `shouldSatisfy` failsWith "cannot mix '+' and '+>'"

  describe "prefix negation" $ do
    it "binds looser than *" $
      exprAs "- x * y" `shouldBe` Right "(- (x * y))"
    it "binds tighter than +" $
      exprAs "- x + y" `shouldBe` Right "((- x) + y)"
    it "is allowed after a lower-precedence operator" $
      exprAs "a == - b" `shouldBe` Right "(a == (- b))"
    it "is rejected after an operator of precedence 6 or more" $
      exprAs "a + - b" `shouldSatisfy` failsWith "prefix '-' cannot follow '+'"
    it "is still subtraction between operands" $
      exprAs "a -b" `shouldBe` Right "(a - b)"

  describe "declared fixities" $ do
    it "apply throughout the module, even before the declaration" $
      moduleAs "x = a <+> b * c\n\ninfixl 1 <+>\n"
        `shouldBe` Right "x = (a <+> (b * c))\n\ninfixl 1 <+>\n"
    it "apply to backtick operators" $
      moduleAs "infixr 0 `seq`\nx = a `seq` b `seq` c\n"
        `shouldBe` Right "infixr 0 `seq`\n\nx = (a `seq` (b `seq` c))\n"
    it "scope over let blocks (including the body) and shadow outer fixities" $
      exprAs "(let infixr 6 -\n     f = a - b - c\n in a - b - c) - d - e"
        `shouldBe` Right "(((let infixr 6 -\n       f = (a - (b - c))\n   in (a - (b - c))) - d) - e)"
    it "scope over where blocks" $
      moduleAs "f = a % b % c\n  where\n    infixr 5 %\n"
        `shouldBe` Right "f = (a % (b % c))\n  where\n    infixr 5 %\n"

  describe "conflicting declarations" $ do
    it "are rejected at the top level" $
      moduleAs "infixl 6 <+>\ninfixr 2 <+>\n" `shouldSatisfy` failsWith "multiple fixity declarations for '<+>'"
    it "are rejected even when identical" $
      moduleAs "infixl 6 <+>\ninfixl 6 <+>\n" `shouldSatisfy` failsWith "multiple fixity declarations for '<+>'"
    it "are rejected within one declaration" $
      moduleAs "infixl 6 <+>, <+>\n" `shouldSatisfy` failsWith "multiple fixity declarations for '<+>'"
    it "are rejected in let blocks" $
      exprAs "let\n  infixl 6 %\n  infixr 5 %\nin x" `shouldSatisfy` failsWith "multiple fixity declarations for '%'"
    it "are rejected in where blocks" $
      moduleAs "f = x\n  where\n    infixl 6 %\n    infixr 5 %\n" `shouldSatisfy` failsWith "multiple fixity declarations for '%'"
    it "do not include overriding a default" $
      moduleAs "infixr 6 +\nx = a + b + c\n" `shouldBe` Right "infixr 6 +\n\nx = (a + (b + c))\n"

  describe "patterns" $ do
    it "resolves constructor operators" $
      patAs "x :: y :: zs" `shouldBe` Right "(x :: (y :: zs))"
    it "mixes constructor application and operators" $
      patAs "Just x :: rest" `shouldBe` Right "(Just x :: rest)"
