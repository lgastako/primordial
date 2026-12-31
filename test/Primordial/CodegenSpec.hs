{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.CodegenSpec
  ( spec_codegen
  ) where

import Primordial.Prelude

import Test.Hspec ( Spec
                  , describe
                  , it
                  , shouldBe
                  )

import qualified Data.Text as T

import Primordial.Run ( runMain )

-- | The shown value of @main@ for a program body.
evalsTo :: Text -> Text -> IO ()
evalsTo src expected = runMain src >>= (`shouldBe` Right expected)

spec_codegen :: Spec
spec_codegen = describe "generated code, run under Node" $ do
  describe "arithmetic" $ do
    it "adds, subtracts and multiplies" $
      "main : Int\nmain = 2 + 3 * 4 - 1" `evalsTo` "13"
    it "divides and takes remainders, flooring like Haskell" $ do
      "main : Int\nmain = (0 - 7) `div` 2" `evalsTo` "-4"
      "main : Int\nmain = (0 - 7) `mod` 3" `evalsTo` "2"
      "main : Int\nmain = 7 `mod` (0 - 3)" `evalsTo` "-2"
    it "negates" $
      "main : Int\nmain = - (3 + 4)" `evalsTo` "-7"
  describe "functions" $ do
    it "recurses" $
      T.unlines
        [ "fact : Int -> Int"
        , "fact n = if n <= 1 then 1 else n * fact (n - 1)"
        , "main : Int"
        , "main = fact 10" ] `evalsTo` "3628800"
    it "runs a million tail calls without growing the stack" $
      T.unlines
        [ "loop : Int -> Int -> Int"
        , "loop acc n = if n == 0 then acc else loop (acc + n) (n - 1)"
        , "main : Int"
        , "main = loop 0 1000000" ] `evalsTo` "500000500000"
    it "supports closures and partial application" $
      T.unlines
        [ "add : Int -> Int -> Int"
        , "add a b = a + b"
        , "twice : (a -> a) -> a -> a"
        , "twice f x = f (f x)"
        , "main : Int"
        , "main = let k = 10 in twice (add k) 1" ] `evalsTo` "21"
    it "takes an argument apart with a lambda case" $
      T.unlines
        [ "sums : [Maybe Int] -> Int -> Int"
        , "sums = \\case"
        , "  [] -> \\n -> n"
        , "  Just x :: rest | x > 10 -> sums rest"
        , "                 | otherwise -> \\case"
        , "    0 -> x + sums rest 0"
        , "    n -> sums rest (n + x)"
        , "  Nothing :: rest -> sums rest"
        , "main : (Int, Int, Maybe Int)"
        , "main = (sums [Just 1, Nothing, Just 20, Just 3] 0, sums [Just 1] 5, Just 4 >>= \\case"
        , "  4 -> Just 2"
        , "  _ -> Nothing)" ] `evalsTo` "[0,4,6,[1,2]]"
    it "hides nothing with the argument of a lambda case" $
      T.unlines
        [ "main : (Int, Int)"
        , "main = let f x = \\case"
        , "             1 -> x"
        , "             n -> x * 10 + n"
        , "       in (f 7 1, f 7 2)" ] `evalsTo` "[0,7,72]"
    it "handles mutually recursive local functions" $
      T.unlines
        [ "main : Int"
        , "main ="
        , "  let even n = if n == 0 then True else odd (n - 1)"
        , "      odd n = if n == 0 then False else even (n - 1)"
        , "  in if even 10 then 1 else 0" ] `evalsTo` "1"
    it "composes with the prelude's operators" $
      T.unlines
        [ "inc : Int -> Int"
        , "inc x = x + 1"
        , "main : Int"
        , "main = (inc . inc) $ 5" ] `evalsTo` "7"
  describe "data and patterns" $ do
    it "matches constructors, including nested ones" $
      T.unlines
        [ "data Shape = Circle Int | Rect Int Int | Empty"
        , "area : Shape -> Int"
        , "area (Circle r) = 3 * r * r"
        , "area (Rect w h) = w * h"
        , "area Empty = 0"
        , "main : Int"
        , "main = area (Circle 2) + area (Rect 3 4) + area Empty" ] `evalsTo` "24"
    it "gives names to values that match, with as-patterns" $ do
      r <- runMain (T.unlines
        [ "data P = P { name : String, size : Int } deriving (Show)"
        , "dedup : [Int] -> [Int]"
        , "dedup (x :: rest@(y :: _)) | x == y = dedup rest"
        , "dedup (x :: xs) = x :: dedup xs"
        , "dedup [] = []"
        , "grow : P -> P"
        , "grow p@P { size = n } = p { size = n + 1 }"
        , "pairs : Maybe (Int, Int)"
        , "pairs = do"
        , "  p@(a, _) <- Just (1, 2)"
        , "  let twice = \\q@(b, c) -> (q, b + c)"
        , "  pure (case twice p of (r@(d, _), e) -> (d + a, e))"
        , "infixr 5 +++"
        , "(+++) : [Int] -> [Int] -> [Int]"
        , "a@(_ :: _) +++ b@all@(_ :: _) = a ++ b ++ all"
        , "a +++ _ = a"
        , "main : String"
        , "main = show (dedup [1, 1, 2, 2, 2, 3, 1], pairs, [1] +++ [2]) <> show (grow (P \"a\" 1))" ])
      r `shouldBe` Right "\"([1, 2, 3, 1], Just (2, 3), [1, 2, 2])P { name = \\\"a\\\", size = 2 }\""
    it "falls through guards to the next equation" $
      T.unlines
        [ "classify : Int -> Int"
        , "classify n | n < 0 = 0 - 1"
        , "classify 0 = 0"
        , "classify n | n > 100 = 2"
        , "classify n = 1"
        , "main : (Int, (Int, (Int, Int)))"
        , "main = (classify (0 - 5), (classify 0, (classify 500, classify 7)))" ]
        `evalsTo` "[0,-1,[0,0,[0,2,1]]]"
    it "uses where bindings across guards" $
      T.unlines
        [ "f : Int -> Int"
        , "f n | big = 1"
        , "    | otherwise = 2"
        , "  where big = n > 10"
        , "main : Int"
        , "main = f 11 * 10 + f 3" ] `evalsTo` "12"
    it "matches lists and tuples" $
      T.unlines
        [ "len : [a] -> Int"
        , "len [] = 0"
        , "len (_ :: xs) = 1 + len xs"
        , "swap : (a, b) -> (b, a)"
        , "swap (a, b) = (b, a)"
        , "main : (Int, Int)"
        , "main = swap (len [1, 2, 3], 9)" ] `evalsTo` "[0,9,3]"
    it "compares values structurally" $
      T.unlines
        [ "main : (Bool, (Bool, Bool))"
        , "main = ([1, 2] == [1, 2], ((1, 2) < (1, 3), \"abc\" == \"abd\"))" ]
        `evalsTo` "[0,[1],[0,[1],[0]]]"
    it "refuses to compare functions" $
      runMain "main : Bool\nmain = (1, \\x -> x) == (1, \\x -> x)\n"
        >>= (`shouldBe` Left "test.prim:2:8: error:\n  functions have no instance of 'Eq'")
    it "short-circuits && and ||" $
      T.unlines
        [ "main : Int"
        , "main = if 1 == 2 && 1 `div` 0 == 1 || 3 == 3 then 5 else 6" ] `evalsTo` "5"
  -- Whether a variable is known to be evaluated depends on the way that the program took to get there.
  describe "values that are evaluated in one branch and used after it" $
    it "are evaluated once, whichever way it goes" $
      T.unlines
        [ "f : Bool -> Bool -> Int -> Int"
        , "f c d x = if c then x + 1 else if d then x + 2 else 0"
        , ""
        , "g : Bool -> Int -> Int"
        , "g c x = (if c then x + 1 else 2) + x"
        , ""
        , "h : Bool -> Int -> Int"
        , "h c x = (if c then 2 else x + 1) + x"
        , ""
        , "k : Int -> Int -> Int"
        , "k c x = (case c of"
        , "  1 -> x"
        , "  _ -> 1) + x"
        , ""
        , "l : Int -> Int -> Int"
        , "l c x = (case c of"
        , "  1 -> 1"
        , "  _ -> x) + x"
        , ""
        , "m : Int -> Int -> Int"
        , "m a b"
        , "  | a == 1 = b + 1"
        , "m a b = b * 2 + a"
        , ""
        , "n : Int -> Maybe Int"
        , "n x = let y = x `div` 2 in case x of"
        , "  4 | y == 2 -> Just y"
        , "  _ -> if x == 1 then Just (y + 1) else Nothing"
        , ""
        , "stop : Bool -> Int -> Int"
        , "stop c y = if c then let z = z + 1 in z else y"
        , ""
        , "big : Char -> Int"
        , "big c = case c of"
        , "  '\\u{f600}' -> 1"
        , "  '\\u{1f600}' -> 2"
        , "  _ -> 3"
        , ""
        , "two : Int -> Int"
        , "two = \\x -> x `div` 2"
        , ""
        , "main = ([f (1 > 2) (2 > 1) (two 10), f (1 < 2) (2 > 1) (two 10)], [g (1 < 2) (two 6), g (2 < 1) (two 6), h (1 < 2) (two 6), h (2 < 1) (two 6)], [k 1 (two 8), k 2 (two 8), l 1 (two 8), l 2 (two 8)], [m 1 (two 4), m 3 (two 4)], map n [4, 1, 3], stop False (two 1), map big ['\\u{f600}', '\\u{1f600}', 'a'])" ] `evalsTo`
          "[0,[1,7,[1,6,[0]]],[1,7,[1,5,[1,5,[1,7,[0]]]]],[1,8,[1,5,[1,5,[1,8,[0]]]]],[1,3,[1,7,[0]]],[1,[1,2],[1,[1,1],[1,[0],[0]]]],0,[1,1,[1,2,[1,3,[0]]]]]"
  describe "strings" $
    it "has literals and compares them" $
      T.unlines
        [ "main : String"
        , "main = if \"b\" > \"a\" then \"yes\" else \"no\"" ] `evalsTo` "\"yes\""
