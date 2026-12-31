{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The compiler that is written in the language itself, as the host runs it for the compiler
-- endpoint. "Primordial.SelfHosted.CompileSpec" compares what it makes of many more programs.
module Primordial.CompilerSpec
  ( spec_compilerCommands
  , spec_compilerFromSeed
  , spec_compilerInHost
  , spec_compilerSwap
  ) where

import Primordial.Prelude

import System.Environment ( getEnvironment
                          , getExecutablePath
                          , lookupEnv
                          , setEnv
                          )
import System.FilePath    ( takeDirectory
                          , (</>)
                          )
import System.Process     ( CreateProcess(..)
                          , proc
                          , readCreateProcessWithExitCode
                          )
import Test.Hspec         ( Spec
                          , describe
                          , it
                          , shouldBe
                          , shouldSatisfy
                          )

import qualified Data.ByteString as BS
import qualified Data.Text       as T

import Primordial.Host ( withTemporaryDir )
import Primordial.Run  ( runNode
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

-- | Runs the executable, and gives its exit code, output and errors.
command :: [([Char], [Char])] -> [[Char]] -> IO (ExitCode, Text, Text)
command variables args = do
  exe  <- primordial
  here <- getEnvironment
  let env' = variables <> filter ((`notElem` map fst variables) . fst) here
  (\(code, out, err) -> (code, cs out, cs err)) <$> readCreateProcessWithExitCode (proc exe args) { env = Just env' } ""

spec_compilerFromSeed :: Spec
spec_compilerFromSeed = describe "the compiler made from the seed" $
  it "is the one that v0 makes" $
    withTemporaryDir "primordial-tests-seed" $ \dir -> do
      r <- runNode "host/bootstrap.mjs" ["seed", "compiler", "prelude", dir </> "made"]
      r `shouldBe` Right ""
      (code, _, _) <- command [] ["compiler", "-o", dir </> "v0"]
      code `shouldBe` ExitSuccess
      names <- lines <$> readFile "prelude/names"
      for_ ("compiler.wasm" : "names" : [ cs n <> ".prim" | n <- names ]) $ \file -> do
        same <- (==) <$> BS.readFile (dir </> "made" </> file) <*> BS.readFile (dir </> "v0" </> file)
        (file, same) `shouldBe` (file, True)

spec_compilerCommands :: Spec
spec_compilerCommands = describe "the commands" $ do
  it "do the same with either compiler, for programs of several files" $
    withTemporaryDir "primordial-tests-commands" $ \dir -> do
      let write name = BS.writeFile (dir </> name) . encodeUtf8 . T.unlines
          same args  = do
            results <- for ["v0", "own", "both"] $ \with -> command [] (args <> ["--with", with])
            let outcomes = [ (code, T.strip out, T.strip err) | (code, out, err) <- results ]
            outcomes `shouldBe` replicate 3 (fromMaybe (ExitSuccess, "", "") (head outcomes))
            pure (fromMaybe (ExitSuccess, "", "") (head outcomes))
      write "p.prim" ["import A", "x = A.y", "f _ = [x]"]
      write "A.prim" ["module A (y) where", "import B as C", "y = C.z"]
      write "B.prim" ["module B (z) where", "z = 1"]
      write "wrong.prim" ["import W", "x = W.y"]
      write "W.prim" ["module W (y) where", "y = 1 + 'c'"]
      write "old.prim" ["import A", "data T = One", "f One = 1"]
      write "new.prim" ["import A", "data T = One | Two", "f One = 1", "f _ = 2"]
      same ["check", dir </> "p.prim"] >>= (`shouldBe` (ExitSuccess, "ok", ""))
      same ["check", "--types", dir </> "p.prim"] >>= (`shouldBe` (ExitSuccess, "f : forall a. a -> [Int]\nx : Int", ""))
      (code, _, err) <- same ["check", dir </> "wrong.prim"]
      (code, T.isInfixOf "W.prim:2:" err) `shouldBe` (ExitFailure 1, True)
      (code2, _, err2) <- same ["build", dir </> "new.prim", "--since", dir </> "old.prim"]
      (code2, T.isInfixOf "new.prim:4:1: error:" err2) `shouldBe` (ExitFailure 1, True)
      modules <- for ["v0", "own", "both"] $ \with -> do
        let out = dir </> with <> ".wasm"
        void (command [] ["build", dir </> "p.prim", "-o", out, "--with", with])
        BS.readFile out
      length (ordNub modules) `shouldBe` 1

  it "say so if the compilers disagree, and the one in the language counts" $
    withTemporaryDir "primordial-tests-disagree" $ \dir -> do
      -- Something else than node, which finds errors in every program.
      -- Another process writes it: a file that this one has open can't be run, and processes that are started for other tests in the
      -- meantime would keep it open.
      written <- readCreateProcessWithExitCode (proc "sh" ["-c", "printf '#!/bin/sh\\necho wrong >&2\\nexit 1\\n' > \"$0\" && chmod +x \"$0\"", dir </> "node"]) ""
      written `shouldBe` (ExitSuccess, "", "")
      path <- fromMaybe "" <$> lookupEnv "PATH"
      let with which = command [("PATH", dir <> ":" <> path)] ["check", "examples/basics.prim", "--with", which]
      (code, out, err) <- with "both"
      (code, out) `shouldBe` (ExitFailure 1, "")
      err `shouldSatisfy` T.isInfixOf "in the language itself found errors, but v0 found no errors. The one in the language counts."
      err `shouldSatisfy` T.isSuffixOf "\nwrong\n"
      with "v0" >>= (`shouldBe` (ExitSuccess, "ok\n", ""))
      with "own" >>= (`shouldBe` (ExitFailure 1, "", "wrong\n"))

spec_compilerSwap :: Spec
spec_compilerSwap = describe "a program that has the compiler in the language itself" $
  for_ ["both", "own"] $ \which -> it (cs ("replaces itself, with " <> which)) $ do
    src <- decodeUtf8 <$> BS.readFile "examples/swap.prim"
    exe <- primordial
    r <- runProgram src $ T.unlines
      [ "{ \"Out\": { \"interface\": \"console\" }, \"Self\": { \"interface\": \"self\", \"approve\": false },"
      , "  \"Compiler\": { \"interface\": \"compiler\", \"with\": \"" <> which <> "\", \"command\": [" <> show exe <> "] } }" ]
    r `shouldBe` Right "counting by 1: 1 2 3\ncounting by 10: 13 23 33\ndone"
