{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The library module @Bytes@, compared with Haskell's.
module Primordial.BytesSpec
  ( prop_bytes
  , spec_bytes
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
                       , forAll
                       , ioProperty
                       , vectorOf
                       , withMaxSuccess
                       , (===)
                       )

import qualified Data.ByteString        as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.Text              as T

import Primordial.Run ( runMain
                      , runMainInStack
                      )

-- | Lists of numbers, of which only the lowest eight bits count, joined and as they are.
prop_bytes :: Property
prop_bytes = withMaxSuccess 3 . forAll (vectorOf 100 (choose (0, 7) >>= \n -> vectorOf n (choose (0, 6) >>= \k -> vectorOf k (choose (-300, 600))))) $ \lists ->
  ioProperty $ do
    shown <- runMain $ T.unlines
      [ "import Bytes"
      , "main = show (map (\\bs -> let whole = Bytes.concat (map Bytes.fromList bs) in (Bytes.toList whole, Bytes.size whole, Bytes.toBase64 whole)) lists)"
      , "lists : [[[Int]]]"
      , "lists = " <> show lists ]
    pure $ (readMaybe . T.unpack =<< (readMaybe . T.unpack =<< rightToMaybe shown :: Maybe Text)) === Just (map expected lists)
  where
    expected :: [[Int]] -> ([Int], Int, Text)
    expected bs = let whole = BS.pack (map fromIntegral (concat bs)) in (map fromIntegral (BS.unpack whole), BS.length whole, cs (B64.encode whole))

spec_bytes :: Spec
spec_bytes = describe "Bytes" $ do
  it "takes strings in UTF-8, and can be compared, shown and appended" $
    [ "import Bytes (Bytes)", "a = Bytes.fromString \"a\\u{e9}\"", "b = Bytes.fromList [97, 195, 169]"
    , "main = show (a == b, a < Bytes.fromList [98], Just (a <> Bytes.empty), Bytes.append b b)" ]
      `gives` "(True, True, Just (Bytes.fromList [97, 195, 169]), Bytes.fromList [97, 195, 169, 97, 195, 169])"

  it "doesn't give what may not be UTF-8 as a string" $ do
    r <- runMain "import Bytes (Bytes(..))\nmain = case Bytes.fromList [255] of\n  Bytes s -> s\n"
    r `shouldSatisfy` isLeft

  it "copes with many in the stack of a browser" $ do
    r <- runMainInStack 1 $ T.unlines
      [ "import Bytes", "upTo : Int -> [Int] -> [Int]", "upTo n xs = if n == 0 then xs else upTo (n - 1) (n :: xs)"
      , "joined = Bytes.concat (map (\\n -> Bytes.fromList [n, n]) (upTo 30000 []))"
      , "main = show (Bytes.size joined, length (Bytes.toList joined), stringLength (Bytes.toBase64 joined))" ]
    r `shouldBe` Right (show ("(60000, 60000, 80000)" :: Text))
  where
    gives ls expected = do
      r <- runMain (T.unlines ls)
      (readMaybe . T.unpack =<< rightToMaybe r) `shouldBe` Just (expected :: Text)
