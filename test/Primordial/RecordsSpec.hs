{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Records, from the source to what programs with them give.
module Primordial.RecordsSpec
  ( spec_records
  ) where

import Primordial.Prelude

import Test.Hspec ( Expectation
                  , Spec
                  , describe
                  , it
                  , shouldBe
                  , shouldSatisfy
                  )

import qualified Data.Text as T

import Primordial.Compile ( checkProgram )
import Primordial.Run     ( runMain )

infix 1 `gives`, `rejected`

gives :: [Text] -> Text -> Expectation
gives src expected = runMain (T.unlines (types <> src)) >>= (`shouldBe` Right expected)

rejected :: [Text] -> Text -> Expectation
rejected src why = messages src `shouldSatisfy` T.isInfixOf why

messages :: [Text] -> Text
messages = either identity (const "accepted") . void . checkProgram "t" . T.unlines . (types <>)

-- | Two records with a field of the same name, and one that contains another.
types :: [Text]
types =
  [ "data Point = Point { x : Int, y : Int } deriving (Eq)"
  , "data Named a = Named { name : String, value : a }"
  , "data Pixel = Pixel { x : Int, at : Point }" ]

spec_records :: Spec
spec_records = do
  describe "a record" $ do
    it "is made with its fields in any order, or by position" $ do
      [ "main = (Point { y = 2, x = 1 }).y" ] `gives` "2"
      [ "main = Point 1 2 == Point { y = 2, x = 1 }" ] `gives` "[1]"
      [ "main = let x = 3 in let y = 4 in (Point { x, y }).y" ] `gives` "4"
    it "is taken apart by the fields that are mentioned" $ do
      [ "f (Point { y = n }) = n", "main = f (Point 1 2)" ] `gives` "2"
      [ "f Point { x, y } = x - y", "main = f (Point 5 2)" ] `gives` "3"
      [ "main = case Pixel 1 (Point 2 3) of", "  Pixel { at = Point { y = 0 } } -> 0", "  Pixel { at = Point { y } } -> y" ] `gives` "3"
    it "has to be covered like any other constructor" $
      [ "f (Point { x = 1 }) = 1", "main = f (Point 1 2)" ] `rejected` "non-exhaustive patterns in 'f'"
    it "is lazy in its fields" $
      [ "main = (Point { x = 1, y = 1 `div` 0 }).x" ] `gives` "1"

  describe "access and update" $ do
    it "work on values of any form" $ do
      [ "p = Pixel 1 (Point 2 3)", "main = p.at.y" ] `gives` "3"
      [ "f : Point -> Int", "f p = negate p.x + p.y", "main = f (Point 1 5)" ] `gives` "4"
      [ "main = (Point 1 2) { x = 7 }.x" ] `gives` "7"
      [ "p = Point 1 2", "main = p { x = p.y, y = p.x } == Point 2 1" ] `gives` "[1]"
    it "bind tighter than application" $ do
      [ "inc n = n + 1", "p = Point 1 2", "main = inc p.y" ] `gives` "3"
      [ "f : Int -> Point -> Int", "f n p = n * p.x", "p = Point 1 2", "main = f 2 p { x = 5 }" ] `gives` "10"
    it "keep nested updates apart" $
      [ "p = Pixel 1 (Point 2 3)", "main = (p { at = p.at { x = p.x + 10 } }).at == Point 11 3" ] `gives` "[1]"
    it "leave composition with spaces alone" $
      [ "f n = n + 1", "g n = n * 2", "main = (f . g) 5" ] `gives` "11"
    it "don't take names of variables" $
      [ "x = 5", "f : Point -> Int", "f p = let y = 1 in x + y + p.x", "main = f (Point 10 20)" ] `gives` "16"
    it "update a field only to its own type" $ do
      [ "n = Named \"a\" 1", "main = (n { value = 2 }).value" ] `gives` "2"
      [ "n = Named \"a\" 1", "main = (n { value = 'c' }).value" ] `rejected` "type mismatch"
      [ "main = (Point 1 2) { x = 'c' }" ] `rejected` "type mismatch"

  describe "which record is meant" $ do
    it "is known from the type of the value" $ do
      [ "f : Point -> Int", "f p = p.x", "g : Pixel -> Int", "g p = p.x", "main = f (Point 1 2) + g (Pixel 10 (Point 3 4))" ] `gives` "11"
      [ "main = foldl (\\n p -> n + p.x) 0 [Point 1 2, Point 3 4]" ] `gives` "4"
    it "is known if only one record in scope has the field" $
      [ "f p = p.y", "main = f (Point 1 2)" ] `gives` "2"
    it "can be found out later in the definition" $ do
      [ "f p = p.x + g p", "g : Point -> Int", "g p = p.y", "main = f (Point 1 2)" ] `gives` "3"
      [ "f p = let a = p.x in a + g p", "g : Point -> Int", "g p = p.y", "main = f (Point 1 2)" ] `gives` "3"
      [ "f q = (\\p -> p.x) q.at", "main = f (Pixel 1 (Point 2 3))" ] `gives` "2"
      [ "f p = let h n = p { x = n } in g (h 5)", "g : Point -> Int", "g p = p.x * p.y", "main = f (Point 1 2)" ] `gives` "10"
      -- One tells what the other is.
      [ "f a b = (a.x, b.x, [a, b], a.y)", "main = case f (Point 1 2) (Point 3 4) of", "  (_, n, _, _) -> n" ] `gives` "3"
    it "has to be said if it can't be found out" $ do
      [ "f p = p.x" ] `rejected` "t:4:7: error:\n  several records have the field 'x': 'Pixel', 'Point'\n  (say which one it is"
      [ "f p = p { x = 1 }" ] `rejected` "several records have the field 'x'"
      [ "f p = (p : Point).x", "main = f (Point 1 2)" ] `gives` "1"
      -- A binding inside is decided when the variable is its own.
      [ "g : Point -> Int", "g q = let f p = p.x in f q" ] `rejected` "several records"
    it "is narrowed down by all the fields of an update" $
      [ "f p = p { x = 1, y = 2 }", "main = f (Point 7 8) == Point 1 2" ] `gives` "[1]"
    it "stays the same for all uses of a definition" $
      [ "f p = p.name", "main = (f (Named \"a\" 1), f (Named \"b\" 'c')) == (\"a\", \"b\")" ] `gives` "[1]"
    it "keeps a field's type from being used at two types" $
      -- a is the field of a parameter, so it is not polymorphic, although its type is not known yet.
      [ "f p = let a = p.x in (a + 1, a == 'c', g p)", "g : Point -> Int", "g p = p.y" ] `rejected` "type mismatch"

  describe "effects in fields" $
    it "are those of the field, and can be used where more are allowed" $
      [ "data Ops = Ops { say : String -> Eff {Console} (), ask : Eff {Llm} () }"
      , "f : Ops -> Eff {Console, Llm} ()", "f ops = do", "  ops.say \"a\"", "  ops.ask", "main = 1" ] `gives` "1"

  describe "mistakes" $ do
    it "in fields are reported" $ do
      [ "main = Point { x = 1 }" ] `rejected` "'Point' also needs 'y'"
      [ "main = Point { x = 1, z = 2 }" ] `rejected` "'Point' has no field 'z'; it has 'x', 'y'"
      [ "main = Point { x = 1, y = 2, x = 3 }" ] `rejected` "the field 'x' is given more than once"
      [ "f p = p { x = 1, x = 3 }" ] `rejected` "the field 'x' is given more than once"
      [ "f (Point { z = 2 }) = 1" ] `rejected` "'Point' has no field 'z'"
      [ "f (Point { x, x = y }) = 1" ] `rejected` "the field 'x' is given more than once"
      [ "main = Just { x = 1 }" ] `rejected` "the fields of 'Just' have no names"
      [ "main = Nowhere { x = 1 }" ] `rejected` "data constructor not in scope: 'Nowhere'"
      [ "main = (Point 1 2).z" ] `rejected` "'Point' has no field 'z'; it has 'x', 'y'"
      [ "f p = p.z" ] `rejected` "no record in scope has the field 'z'"
      [ "f p = p { x = 1, name = \"a\" }" ] `rejected` "no record in scope has all of the fields 'x', 'name'"
      [ "main = 'c'.x" ] `rejected` "a value of the type Char has no fields"
      [ "f : a -> Int", "f p = p.x" ] `rejected` "a value of the type a has no fields"
    it "elsewhere don't lead to more errors" $
      T.count "error:" (messages [ "p = 1 + 'c'", "f = p.x" ]) `shouldBe` 1
    it "in declarations are reported" $ do
      [ "data T = T { a : Int, a : Int }" ] `rejected` "multiple declarations of field 'a'"
      [ "data T = A { a : Int } | B" ] `rejected` "only a type with one constructor can have names for its fields"
    it "say what to do about a composition" $ do
      [ "f n = n + 1", "g n = n", "main = f.g 1" ] `rejected` "a function has no fields\n  (to compose functions, put spaces around the dot)"
      [ "main = negate.negate 1" ] `rejected` "put spaces around the dot"

  describe "records of other modules" $ do
    let shapes = [ "module Shapes (Box(..), Secret, secret) where", "data Box = Box { width : Int }"
                 , "data Secret = Secret { code : Int } deriving (Eq)", "secret = Secret { code = 7 }" ]
    it "can be used without the module's name in front of the fields" $ do
      ("import Shapes" : [ "b = Shapes.Box { width = 3 }", "main = b.width + (b { width = 4 }).width" ] <> shapes) `givesAlone` "7"
      ("import Shapes (Box(..))" : [ "f (Box { width }) = width", "main = f (Box 3)" ] <> shapes) `givesAlone` "3"
      ("import Shapes" : [ "main = Shapes.secret == Shapes.secret" ] <> shapes) `givesAlone` "[1]"
    it "keep the fields of abstract types private" $ do
      ("import Shapes" : [ "main = Shapes.secret.code" ] <> shapes) `rejectedAlone` "the fields of 'Secret' are private to the module 'Shapes'"
      ("import Shapes" : [ "main = Shapes.secret { code = 1 }" ] <> shapes) `rejectedAlone` "private to the module 'Shapes'"
      ("import Shapes" : [ "f s = s.code" ] <> shapes) `rejectedAlone` "no record in scope has the field 'code'"
  where
    givesAlone src expected = runMain (T.unlines src) >>= (`shouldBe` Right expected)
    rejectedAlone src why = either identity (const "accepted") (void (checkProgram "t" (T.unlines src))) `shouldSatisfy` T.isInfixOf why
