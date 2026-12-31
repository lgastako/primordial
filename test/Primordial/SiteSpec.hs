{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The programs on the site (docs/) do what the page says.
module Primordial.SiteSpec ( spec_site ) where

import Primordial.Prelude

import System.FilePath ( (</>) )
import Test.Hspec      ( Spec
                       , describe
                       , it
                       , shouldBe
                       , shouldSatisfy
                       )

import qualified Data.ByteString as BS
import qualified Data.Text       as T

import Primordial.Run ( command
                      , withTemporaryDir
                      )

spec_site :: Spec
spec_site = describe "the programs on the site" $ do
  it "replace themselves" $
    run "swap" >>= (`shouldBe` (ExitSuccess, "total: 1\ntotal: 11\n", ""))
  it "miss a case, with the error that the page shows" $ do
    (code, out, err) <- command "bin/primordial" ["check", example "shapes"]
    page             <- decodeUtf8 <$> BS.readFile "docs/index.html"
    let message = T.strip (snd (T.breakOn "shapes.prim:" (out <> err)))
    code `shouldBe` ExitFailure 1
    message `shouldSatisfy` T.isInfixOf "not matched: Triangle _ _"
    page `shouldSatisfy` T.isInfixOf message
  it "ask a model" $
    run "effects" >>= (`shouldBe` (ExitSuccess, "What do you want to know?\nBecause.\n", ""))
  it "use records" $
    run "records" >>= (`shouldBe` (ExitSuccess, "[(\"beans\", 18), (\"maize\", 25)]\n", ""))
  where
    run :: FilePath -> IO (ExitCode, Text, Text)
    run name = withTemporaryDir "primordial-tests-site" $ \dir -> do
      BS.writeFile (dir </> "b.json") bindings
      command "bin/primordial" ["run", example name, "--bindings", dir </> "b.json"]

    example :: FilePath -> FilePath
    example name = "docs/_includes/examples/" <> name <> ".prim"

    bindings :: ByteString
    bindings = "{ \"Out\": { \"interface\": \"console\" }, \"Self\": { \"interface\": \"self\", \"approve\": false }\
               \, \"Compiler\": { \"interface\": \"compiler\" }\
               \, \"Chat\": { \"interface\": \"llm\", \"provider\": \"fake\", \"replies\": [\"Because.\"] } }"
