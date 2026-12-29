{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Which definition a name stands for, with the prelude in scope.
module Primordial.ResolveSpec
  ( spec_resolve
  ) where

import Primordial.Prelude

import Test.Hspec ( Expectation
                  , Spec
                  , describe
                  , it
                  , shouldBe
                  , shouldSatisfy
                  )

import qualified Data.ByteString as BS
import qualified Data.Text       as T

import Primordial.Compile ( checkProgram
                          , compileProgram
                          , parseWithPrelude
                          )
import Primordial.Run     ( runMain )
import Primordial.Syntax.Pretty ( renderModules )

gives :: [Text] -> Text -> Expectation
gives src expected = runMain (T.unlines src) >>= (`shouldBe` Right expected)

accepted :: [Text] -> Expectation
accepted src = void (checkProgram "t" (T.unlines src)) `shouldBe` Right ()

rejected :: [Text] -> Text -> Expectation
rejected src why =
  void (checkProgram "t" (T.unlines src)) `shouldSatisfy` either (T.isInfixOf why) (const False)

spec_resolve :: Spec
spec_resolve = do
  describe "a program that defines what the prelude has" $ do
    it "doesn't change the prelude" $ do
      [ "map _ xs = []", "main = length (concatMap (\\x -> [x]) [1, 2])" ] `gives` "2"
      [ "data Token = Word String | End", "data Stream = Stream", "main = 1" ] `gives` "1"
      [ "bindEff : Int", "bindEff = 1", "data Eff = Wire", "main : Int", "main = 1" ] `gives` "1"
    it "has to say which it means where it uses the name" $ do
      [ "map : Int -> Int", "map x = x", "main = map 1" ]
        `rejected` "t:3:8: error:\n  'map' is ambiguous: both this program and the prelude define it\n  to use this program's, begin it with: import Prelude hiding (map)"
      [ "a <> b = a + b", "main = 1 <> 2" ] `rejected` "import Prelude hiding ((<>))"
      [ "data Token = Word | End", "f x = case x of", "  Word -> 1", "  End -> 2" ] `rejected` "'End' is ambiguous"
      [ "data Maybe = No", "f : Maybe -> Int", "f _ = 1" ] `rejected` "'Maybe' is ambiguous"
      [ "div a b = a", "main = 4 `div` 2" ] `rejected` "'div' is ambiguous"
    it "is told once about each name" $
      either (T.count "ambiguous") (const 0) (void (checkProgram "t" "map x = x\nmain = (map 1, map 2, map 3)\n")) `shouldBe` 1
    it "can use local variables of any name" $ do
      [ "main = f 3 where", "  f map = let length = map + 1 in length" ] `gives` "4"
      [ "main = (\\seq div -> seq - div) 5 2" ] `gives` "3"

  describe "hiding" $ do
    it "leaves the program's own definition" $ do
      [ "import Prelude hiding (map, (<>))", "map x = x + 1", "a <> b = a * b", "main = map 2 <> 3" ] `gives` "9"
      [ "import Prelude hiding (div)", "div a b = a", "main = 4 `div` 2" ] `gives` "4"
    it "hides a type with its constructors, or a constructor" $ do
      [ "import Prelude hiding (Stream(..))", "data Stream = End | Next", "f : Stream -> Int", "f End = 1", "f Next = 2", "main = f Next" ] `gives` "2"
      [ "import Prelude hiding (End)", "data Token = Word | End", "f End = 1", "f Word = 2", "main = f End" ] `gives` "1"
      accepted [ "import Prelude hiding (Stream)", "f x = case x of", "  End -> 1", "  _ -> 2" ]
    it "takes the name out of scope, also of what is built in" $ do
      [ "import Prelude hiding (map)", "main = map" ] `rejected` "variable not in scope: 'map'"
      [ "import Prelude hiding (ord)", "main = ord 'a'" ] `rejected` "variable not in scope: 'ord'"
      [ "import Prelude hiding (Bool(..))", "main = True" ] `rejected` "data constructor not in scope: 'True'"
    it "can be spread over several imports" $
      [ "import Prelude hiding (map)", "import Prelude hiding (zip)", "map = 1", "zip = 2", "main = map + zip" ] `gives` "3"
    it "is only for names that exist, and for the prelude" $ do
      [ "import Prelude hiding (mapp)", "main = 1" ] `rejected` "the prelude has no 'mapp' to hide"
      [ "import Shapes", "main = 1" ] `rejected` "t:1:1: error:\n  there is no module 'Shapes'"

  describe "syntax" $ do
    it "always means what the prelude and the language define" $ do
      [ "import Prelude hiding (bindEff, Bool(..))", "data Bool = Yes | No", "bindEff = 1"
        , "f = do", "  x <- pure 1", "  pure (x + bindEff)"
        , "main = if 1 < 2 then case f of", "    Done x -> x", "    _ -> 0", "  else 3" ] `gives` "2"
    it "doesn't take the program's otherwise for a catch-all" $ do
      [ "import Prelude hiding (otherwise)", "otherwise = 1 < 2", "f x", "  | otherwise = x" ] `rejected` "non-exhaustive"
      [ "f : Bool -> Int", "f otherwise", "  | otherwise = 1" ] `rejected` "non-exhaustive"

  describe "fixity" $ do
    let shown src = renderModules <$> parseWithPrelude "t" (T.unlines src)
    it "comes with the prelude's operators" $
      shown [ "x = a <> b <> c $! d" ] `shouldBe` Right "x = ((a <> (b <> c)) $! d)\n"
    it "belongs to a definition, not to the operator's name" $ do
      shown [ "import Prelude hiding ((<>))", "a <> b = a", "x = a <> b <> c" ]
        `shouldBe` Right "import Prelude hiding ((<>))\n\na <> b = a\n\nx = ((a <> b) <> c)\n"
      shown [ "x = let a <> b = a in a <> b <> c" ] `shouldSatisfy` either (const False) (T.isInfixOf "((a <> b) <> c)")

  describe "types with the same name" $
    it "are different, and errors tell them apart" $
      [ "data Result = Fine", "f x = fromOk x (Ok Fine)", "main = fromOk 1 Fine" ]
        `rejected` "expected: Prelude.Result t1 Int\n    actual:   Main.Result"

  describe "entry points" $
    it "have the types of the prelude" $
      void (compileProgram "t" "import Prelude hiding (Resolver)\ndata Resolver = R\nmain : Resolver -> Eff r ()\nmain R = pure ()\n")
        `shouldSatisfy` either (T.isInfixOf "'main' must have the type") (const False)

  describe "the examples" $
    it "check" $ for_ [ "basics", "chat", "handlers", "swap" ] $ \name -> do
      src <- decodeUtf8 <$> BS.readFile ("examples/" <> name <> ".prim")
      void (checkProgram "example" src) `shouldBe` Right ()
