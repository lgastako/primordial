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

import System.FilePath    ( (</>) )
import Test.Hspec         ( Spec
                          , describe
                          , it
                          , shouldBe
                          , shouldSatisfy
                          )

import qualified Data.ByteString as BS
import qualified Data.Text       as T

import Primordial.Run        ( command
                             , runNode
                             , runProgram
                             , v0
                             , withTemporaryDir
                             )
import Primordial.Syntax.AST ( compilerModules )

primordial :: [([Char], [Char])] -> [[Char]] -> IO (ExitCode, Text, Text)
primordial variables = command variables "bin/primordial"

spec_compilerInHost :: Spec
spec_compilerInHost = describe "the compiler in the language itself, in a thread of the host" $
  it "gives the same as v0, and can be stopped" $ do
    r <- runNode "--test" ["--test-timeout=60000", "host/test/compiler/check.mjs"]
    void r `shouldBe` Right ()

spec_compilerFromSeed :: Spec
spec_compilerFromSeed = describe "the compiler made from the seed" $
  it "is the one that v0 makes" $
    withTemporaryDir "primordial-tests-seed" $ \dir -> do
      (code, _, _) <- primordial [] ["compiler", "-o", dir]
      code `shouldBe` ExitSuccess
      haskell   <- v0
      (code', _, err) <- command [] haskell ["build", "compiler/Endpoint.prim", "-o", dir </> "v0.wasm"]
      (code', err) `shouldBe` (ExitSuccess, "")
      same <- (==) <$> BS.readFile (dir </> "compiler.wasm") <*> BS.readFile (dir </> "v0.wasm")
      same `shouldBe` True
      names <- lines <$> readFile (dir </> "names")
      names `shouldBe` compilerModules

spec_compilerCommands :: Spec
spec_compilerCommands = describe "the commands" $ do
  it "do the same with either compiler, for programs of several files" $
    withTemporaryDir "primordial-tests-commands" $ \dir -> do
      let write name = BS.writeFile (dir </> name) . encodeUtf8 . T.unlines
          same args  = do
            results <- for ["v0", "own", "both"] $ \with -> primordial [] (args <> ["--with", with])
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
        void (primordial [] ["build", dir </> "p.prim", "-o", out, "--with", with])
        BS.readFile out
      length (ordNub modules) `shouldBe` 1

  it "say so if the compilers disagree, and the one in the language counts" $
    withTemporaryDir "primordial-tests-disagree" $ \dir -> do
      -- Something else than v0, which finds errors in every program.
      -- Another process writes it: a file that this one has open can't be run, and processes that are started for other tests in the
      -- meantime would keep it open.
      written <- command [] "sh" ["-c", "printf '#!/bin/sh\\necho wrong >&2\\nexit 1\\n' > \"$0\" && chmod +x \"$0\"", dir </> "wrong"]
      written `shouldBe` (ExitSuccess, "", "")
      let with exe which = primordial [("PRIMORDIAL_V0", dir </> exe)] ["check", "examples/basics.prim", "--with", which]
      (code, out, err) <- with "wrong" "both"
      (code, out) `shouldBe` (ExitSuccess, "ok\n")
      err `shouldSatisfy` T.isInfixOf "in the language itself found no errors, but v0 found errors. The one in the language counts."
      with "wrong" "own" >>= (`shouldBe` (ExitSuccess, "ok\n", ""))
      with "wrong" "v0" >>= (`shouldBe` (ExitFailure 1, "", "wrong\n"))
      -- It isn't needed.
      (code', out', err') <- with "missing" "both"
      (code', out') `shouldBe` (ExitSuccess, "ok\n")
      err' `shouldSatisfy` T.isPrefixOf "not compared with v0: "

  it "say what is wrong with a command line" $
    for_ [ (["bake"], "there is no command 'bake'"), (["check"], "it has to be: primordial check FILE"), (["check", "a", "--fast"], "--fast")
         , (["run", "a"], "it needs --bindings"), (["check", "a", "--with", "x"], "--with has to be 'both', 'own' or 'v0'") ] $ \(args, why) -> do
      (code, _, err) <- primordial [] args
      code `shouldBe` ExitFailure 2
      err `shouldSatisfy` T.isInfixOf why

  it "print a program back" $ do
    primordial [] ["parse", "examples/Shapes.prim"] >>= \(code, out, _) -> (code, T.isInfixOf "module Shapes (" out) `shouldBe` (ExitSuccess, True)
    primordial [] ["parse", "--ast", "examples/Shapes.prim"] >>= \(code, out, _) -> (code, T.isPrefixOf "[Module (Just (Header " out) `shouldBe` (ExitSuccess, True)

spec_compilerSwap :: Spec
spec_compilerSwap = describe "a program that has the compiler in the language itself" $
  for_ ["both", "own"] $ \which -> it (cs ("replaces itself, with " <> which)) $ do
    src <- decodeUtf8 <$> BS.readFile "examples/swap.prim"
    r <- runProgram src $ T.unlines
      [ "{ \"Out\": { \"interface\": \"console\" }, \"Self\": { \"interface\": \"self\", \"approve\": false },"
      , "  \"Compiler\": { \"interface\": \"compiler\", \"with\": \"" <> which <> "\" } }" ]
    r `shouldBe` Right "counting by 1: 1 2 3\ncounting by 10: 13 23 33\ndone"
