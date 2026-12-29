{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.LazinessSpec
  ( spec_laziness
  , spec_laziness_effects
  , spec_laziness_stack
  ) where

import Primordial.Prelude

import Test.Hspec ( Spec
                  , describe
                  , it
                  , shouldBe
                  , shouldSatisfy
                  )

import qualified Data.Text as T

import Primordial.Run ( runMain
                      , runMainInStack
                      , runProgram
                      )

evalsTo :: [Text] -> Text -> IO ()
evalsTo src expected = runMain (T.unlines src) >>= (`shouldBe` Right expected)

failsWith :: [Text] -> Text -> IO ()
failsWith src expected =
  runMain (T.unlines src) >>= (`shouldSatisfy` either (T.isInfixOf expected) (const False))

-- | A function whose result can't be evaluated.
boom :: [Text]
boom = [ "boom : Int -> Int", "boom n = n `div` 0" ]

spec_laziness :: Spec
spec_laziness = describe "laziness" $ do
  describe "what is not needed is not evaluated" $ do
    it "arguments" $
      (boom <> [ "first : a -> b -> a", "first a _ = a", "main : Int", "main = first 1 (boom 2)" ])
        `evalsTo` "1"
    it "arguments needed on only one path" $
      (boom <> [ "pick : Bool -> Int -> Int", "pick b x = if b then x else 0"
               , "main : Int", "main = pick False (boom 2)" ]) `evalsTo` "0"
    it "let and where bindings" $
      (boom <> [ "f : Int -> Int", "f n | n > 0 = 1", "    | otherwise = bad", "  where bad = boom n"
               , "main : Int", "main = let unused = boom 1 in f 1" ]) `evalsTo` "1"
    it "constructor fields, tuples and list elements" $
      (boom <> [ "main : (Int, Int)"
               , "main = (length [boom 1, boom 2], case (boom 1, 5) of (_, y) -> y)" ]) `evalsTo` "[0,2,5]"
    it "a value matched only by a variable" $
      (boom <> [ "main : Int", "main = case boom 1 of x -> 3" ]) `evalsTo` "3"
    it "what an as-pattern names, unless the pattern looks at it" $ do
      (boom <> [ "f : Int -> Int", "f x@_ = 3", "g : Int -> Int", "g x@y = 4", "main : (Int, Int)", "main = (f (boom 1), g (boom 1))" ]) `evalsTo` "[0,3,4]"
      (boom <> [ "f : Maybe Int -> Int", "f m@(Just _) = 3", "f m = 4", "main : Int", "main = f (Just (boom 1))" ]) `evalsTo` "3"
    it "the arguments of a user's own short-circuiting function" $
      (boom <> [ "orElse : Bool -> Bool -> Bool", "orElse True _ = True", "orElse False b = b"
               , "main : Bool", "main = orElse True (boom 1 == 0)" ]) `evalsTo` "[1]"
    it "top-level values" $
      (boom <> [ "bad : Int", "bad = boom 1", "main : Int", "main = 4" ]) `evalsTo` "4"
  describe "what is needed is evaluated" $ do
    it "arguments that are used" $
      (boom <> [ "main : Int", "main = (\\x -> x + 1) (boom 1)" ]) `failsWith` "divide by zero"
    it "scrutinees, by a later equation when the first doesn't look" $
      [ "f : Int -> Int -> Int", "f 0 _ = 0", "f _ 1 = 10", "f a b = a + b"
      , "main : (Int, (Int, Int))", "main = (f 0 (1 `div` 0), (f 5 1, f 5 (1 + 1)))" ] `evalsTo` "[0,0,[0,10,7]]"
    it "the first argument of seq, and of $!" $ do
      (boom <> [ "main : Int", "main = boom 1 `seq` 2" ]) `failsWith` "divide by zero"
      (boom <> [ "main : Int", "main = (\\_ -> 2) $! boom 1" ]) `failsWith` "divide by zero"
      [ "main : Int", "main = 1 `seq` 2 + 3" ] `evalsTo` "5"
    it "only as far as the outermost constructor" $
      (boom <> [ "main : Int", "main = [boom 1] `seq` 2" ]) `evalsTo` "2"
  describe "infinite and recursive values" $ do
    it "takes a prefix of an infinite list" $
      [ "from : Int -> [Int]", "from n = n :: from (n + 1)"
      , "main : [Int]", "main = take 3 (filter (\\x -> x `mod` 7 == 0) (from 1))" ]
        `evalsTo` "[1,7,[1,14,[1,21,[0]]]]"
    it "allows top-level values defined in terms of themselves" $
      [ "zipSum : [Int] -> [Int] -> [Int]", "zipSum (x :: xs) (y :: ys) = (x + y) :: zipSum xs ys"
      , "zipSum _ _ = []", "fibs : [Int]", "fibs = 0 :: 1 :: zipSum fibs (drop 1 fibs)"
      , "main : [Int]", "main = drop 48 (take 50 fibs)" ]
        `evalsTo` "[1,4807526976,[1,7778742049,[0]]]"
    it "allows local values defined in terms of each other" $
      [ "main : [Int]", "main = let xs = 1 :: ys", "           ys = 2 :: xs", "       in take 5 xs" ]
        `evalsTo` "[1,1,[1,2,[1,1,[1,2,[1,1,[0]]]]]]"
    it "ties a knot through a function and a value" $
      [ "main : Int", "main = let f n = if n == 0 then 1 else n * f (n - 1) + k * 0", "           k = f 0", "       in f 5" ]
        `evalsTo` "120"
    it "reports a value that depends on itself" $
      [ "main : Int", "main = let x = x + 1 in x" ] `failsWith` "a value depends on itself"
  it "evaluates a shared value once" $
    -- 2^60 additions if each level evaluated its two uses separately
    [ "double : Int -> Int -> Int", "double 0 x = x", "double n x = let y = double (n - 1) x in y + y"
    , "pairs : Int -> (Int, Int)", "pairs 0 = (1, 1)"
    , "pairs n = let p = pairs (n - 1) in (case p of (a, b) -> a + b, case p of (a, b) -> a + b)"
    , "main : (Int, Int)", "main = (double 60 1, case pairs 60 of (a, _) -> a)" ]
      `evalsTo` "[0,1152921504606846976,1152921504606846976]"

spec_laziness_effects :: Spec
spec_laziness_effects = describe "effects in a lazy language" $ do
  let out body = T.unlines $
        [ "main : Resolver -> Eff {Console} ()", "main res = do", "  r <- resolve res console \"Out\""
        , "  case r of", "    Err _ -> pure ()", "    Ok out -> do" ] <> map ("      " <>) body
      printed body = runProgram (out body) "{\"Out\": {\"interface\": \"console\"}}"
  it "performs effects in order, whatever order values are evaluated in" $
    printed [ "let b = consolePrint out \"b\"", "let a = consolePrint out \"a\"", "a", "b", "a" ]
      >>= (`shouldBe` Right "a\nb\na")
  it "does not perform an effect that is only mentioned" $
    printed [ "let unused = consolePrint out \"no\"", "_ <- pure (consolePrint out \"no\")", "consolePrint out \"yes\"" ]
      >>= (`shouldBe` Right "yes")
  it "ignores an unused result that can't be evaluated" $
    printed [ "x <- pure (1 `div` 0)", "consolePrint out \"fine\"" ] >>= (`shouldBe` Right "fine")
  it "evaluates a request completely before the host sees it" $
    printed [ "consolePrint out (concatStrings (map showInt (take 3 (filter (\\x -> x > 1) [1, 2, 3, 4]))))" ]
      >>= (`shouldBe` Right "234")
  it "explains an error found while the host reads a request" $
    printed [ "consolePrint out (showInt (1 `div` 0))" ]
      >>= (`shouldSatisfy` either (T.isInfixOf "runtime error: divide by zero") (const False))

spec_laziness_stack :: Spec
spec_laziness_stack = describe "the stack" $ do
  it "does not build up an accumulator, even one tested on only some paths" $
    [ "go : Int -> Int -> Int -> Int", "go a b n = if n == 0 then a + b else go (a + n) (b - n) (n - 1)"
    , "main : Int", "main = go 0 0 1000000" ] `evalsTo` "0"
  it "does not build up an accumulator that each equation has a name of its own for" $
    [ "size : Int -> Int", "size n = if n > 5 then 2 else 1"
    , "total : Int -> [Int] -> Int", "total n [] = n", "total m (x :: xs) = total (m + size x) xs"
    , "main : Int", "main = total 0 (replicate 1000000 9)" ] `evalsTo` "2000000"
  it "does not build up an accumulator that has a name from an as-pattern" $
    [ "size : Int -> Int", "size n = if n > 5 then 2 else 1"
    , "total : Int -> [Int] -> Int", "total n@_ [] = n", "total m@k (x :: xs) = total (k + size x) xs"
    , "main : Int", "main = total 0 (replicate 1000000 9)" ] `evalsTo` "2000000"
  it "does not build up an accumulator in a local function" $
    [ "main : Int", "main = go 0 1000000", "  where go acc n = if n == 0 then acc else go (acc + n) (n - 1)" ]
      `evalsTo` "500000500000"
  it "folds and measures long lists" $
    [ "main : (Int, Int)", "main = (foldl (\\a b -> a + b) 0 (replicate 1000000 1), length (replicate 1000000 1))" ]
      `evalsTo` "[0,1000000,1000000]"
  it "does not build up a counter that is never demanded along the way" $
    [ "from : Int -> [Int]", "from n = n :: from (n + 1)"
    , "main : Maybe Int", "main = last (take 1000000 (from 1))" ] `evalsTo` "[1,1000000]"
  it "leaves arithmetic on a value that can't be evaluated alone" $
    [ "keep : Int -> Int -> [Int]", "keep a b = [a + 1, b + 1, a + b]"
    , "main : (Int, Int)", "main = case keep (1 `div` 0) 2 of", "  xs -> (length xs, sum2 (drop 1 (take 2 xs)))"
    , "sum2 : [Int] -> Int", "sum2 xs = foldl (\\a b -> a + b) 0 xs" ] `evalsTo` "[0,3,3]"
  it "compares long lists" $
    [ "main : Bool", "main = replicate 300000 1 == replicate 300000 1" ] `evalsTo` "[1]"
  it "has room for deep recursion that isn't in tail position" $
    [ "total : [Int] -> Int", "total [] = 0", "total (x :: xs) = x + total xs"
    , "main : Int", "main = total (replicate 100000 1)" ] `evalsTo` "100000"
  describe "is hardly used by the prelude's string functions, so they work with a browser's 1 MB" $ do
    it "is overflowed by recursion that is as deep as these strings are long" $
      runMainInStack 1 (T.unlines
        [ "total : [Int] -> Int", "total [] = 0", "total (x :: xs) = x + total xs"
        , "main : Int", "main = total (replicate 100000 1)" ])
        >>= (`shouldSatisfy` either (T.isInfixOf "stack overflow") (const False))
    for_ [ ("unpack and stringLength", "stringLength long", "100000")
         , ("pack", "stringLength (pack (replicate 100000 '\\u{1F600}'))", "100000")
         , ("splitLines, one long line", "map stringLength (splitLines (long <> \"\\n\" <> long))", "[1,100000,[1,100000,[0]]]")
         , ("splitLines, many lines", "length (splitLines (pack (replicate 100000 '\\n')))", "100001")
         , ("concatStrings", "stringLength (concatStrings (replicate 20000 \"a\"))", "20000")
         , ("intercalate", "stringLength (intercalate \",\" (replicate 20000 \"a\"))", "39999")
         ] $ \(name, body, expected) ->
      it (T.unpack name) $
        runMainInStack 1 (T.unlines
          [ "long : String", "long = pack (replicate 100000 'a')", "main = " <> body ])
          >>= (`shouldBe` Right expected)
  describe "is hardly used by long folds, combined ones included" $
    for_ [ ("a list", "foldList foldSum (replicate 300000 1)", "300000")
         , ("two at once", "foldList (bothFolds (\\a b -> (a, b)) foldSum foldCount) (replicate 300000 2)", "[0,600000,300000]")
         , ("every way to combine them", T.unwords
              [ "foldList (mapFold (\\n -> n + 1) (mapMaybeFold (\\x -> if x == 1 then Just 5 else Nothing)"
              , "(mapFoldInput (\\x -> x * 2) (bothFolds (\\a b -> a - b) foldSum foldCount)))) (concat (replicate 150000 [1, 2]))" ], "1350001")
         , ("the last value", "foldList foldLast (replicate 300000 1)", "[1,1]")
         , ("text", "stringLength (foldList foldText (replicate 20000 \"a\"))", "20000")
         , ("step by step", "foldResult (foldl stepFold (bothFolds (\\a b -> a + b) foldSum foldCount) (replicate 300000 1))", "600000")
         ] $ \(name, body, expected) ->
      it (T.unpack name) $
        runMainInStack 1 ("main = " <> body) >>= (`shouldBe` Right expected)
  it "says so when recursion is too deep" $
    [ "f : Int -> Int", "f n = 1 + f (n + 1)", "main : Int", "main = f 0" ] `failsWith` "stack overflow"
