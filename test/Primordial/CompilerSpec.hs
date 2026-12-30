{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The compiler that is written in the language itself, as the host runs it for the compiler
-- endpoint. "Primordial.SelfHosted.CompileSpec" compares what it makes of many more programs.
module Primordial.CompilerSpec
  ( spec_compilerInHost
  , spec_compilerSwap
  ) where

import Primordial.Prelude

import System.Environment ( getExecutablePath
                          , setEnv
                          )
import System.FilePath    ( takeDirectory
                          , (</>)
                          )
import Test.Hspec         ( Spec
                          , describe
                          , it
                          , shouldBe
                          )

import qualified Data.ByteString as BS
import qualified Data.Text       as T

import Primordial.Run ( runNode
                      , runProgram
                      )

primordial :: IO FilePath
primordial = getExecutablePath <&> \path -> takeDirectory (takeDirectory path) </> "primordial" </> "primordial"

spec_compilerInHost :: Spec
spec_compilerInHost = describe "the compiler in the language itself, in a thread of the host" $
  it "gives the same as v0, and can be stopped" $ do
    setEnv "PRIMORDIAL" =<< primordial
    r <- runNode "--test" ["--test-timeout=60000", "host/test/compiler/check.mjs"]
    void r `shouldBe` Right ()

spec_compilerSwap :: Spec
spec_compilerSwap = describe "a program that is compiled by the compiler in the language itself" $
  it "replaces itself" $ do
    src <- decodeUtf8 <$> BS.readFile "examples/swap.prim"
    exe <- primordial
    r <- runProgram src $ T.unlines
      [ "{ \"Out\": { \"interface\": \"console\" }, \"Self\": { \"interface\": \"self\", \"approve\": false },"
      , "  \"Compiler\": { \"interface\": \"compiler\", \"with\": \"own\", \"command\": [" <> show exe <> "] } }" ]
    r `shouldBe` Right "counting by 1: 1 2 3\ncounting by 10: 13 23 33\ndone"
