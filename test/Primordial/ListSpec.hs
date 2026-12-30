{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The library module @List@, compared with Haskell's.
module Primordial.ListSpec
  ( prop_list
  , spec_list
  ) where

import Primordial.Prelude

import Test.Hspec      ( Spec
                       , describe
                       , it
                       , shouldBe
                       , shouldSatisfy
                       )
import Test.QuickCheck ( Property
                       , choose
                       , counterexample
                       , forAll
                       , ioProperty
                       , property
                       , vectorOf
                       , withMaxSuccess
                       , (===)
                       )

import qualified Data.Text as T

import Primordial.Run ( runMain
                      , runMainInStack
                      )

-- | The second numbers tell whether what is equal stays in its order.
prop_list :: Property
prop_list = withMaxSuccess 3 . forAll (vectorOf 100 (choose (0, 40) >>= \n -> vectorOf n ((,) <$> choose (-9, 9) <*> choose (0, 99)))) $ \lists ->
  ioProperty $ do
    shown <- runMain $ T.unlines
      [ "import List (sort, sortOn)"
      , "main = show (map (\\xs -> (sort xs, sortOn (\\(k, _) -> k) xs)) lists)"
      , "lists : [[(Int, Int)]]"
      , "lists = " <> show (lists :: [[(Int, Int)]]) ]
    pure $ case readMaybe . T.unpack =<< (readMaybe . T.unpack =<< rightToMaybe shown :: Maybe Text) of
      Nothing    -> counterexample (cs (T.take 2000 (either identity identity shown))) (property False)
      Just found -> found === [ (sort xs, sortOn fst xs) | xs <- lists ]

spec_list :: Spec
spec_list = describe "List" $ do
  it "sorts whatever has an order" $
    [ "import List", "main = show (List.sort [\"b\", \"\", \"a\"], List.sortOn stringLength [\"ccc\", \"a\", \"bb\", \"b\"])" ]
      `gives` "([\"\", \"a\", \"b\"], [\"a\", \"b\", \"bb\", \"ccc\"])"

  it "leaves its names to programs that don't import it" $
    [ "sort = 1", "main = show sort" ] `gives` "1"

  it "has a name that programs can't use for a module of their own" $ do
    r <- runMain "main = 1\nmodule List () where\n"
    r `shouldSatisfy` either ("there is already a module 'List', which comes with the compiler" `T.isInfixOf`) (const False)

  it "copes with long lists in the stack of a browser" $ do
    r <- runMainInStack 1 $ T.unlines
      [ "import List (sort, sortOn)", "upTo : Int -> [Int] -> [Int]", "upTo n xs = if n == 0 then xs else upTo (n - 1) (n :: xs)"
      , "ns = upTo 30000 []", "mixed = map (\\n -> n * 7919 `mod` 30011) ns"
      , "ascending : [Int] -> Bool", "ascending (x :: y :: rest) = x <= y && ascending (y :: rest)", "ascending _ = True"
      , "main = show (sort ns == ns, sortOn negate ns == reverse ns, (ascending (sort mixed), foldl (+) 0 (sort mixed) == foldl (+) 0 mixed))" ]
    r `shouldBe` Right (show ("(True, True, (True, True))" :: Text))
  where
    gives ls expected = do
      r <- runMain (T.unlines ls)
      (readMaybe . T.unpack =<< rightToMaybe r) `shouldBe` Just (expected :: Text)
