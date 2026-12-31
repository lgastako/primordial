{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The compiler as the host runs it, for the compiler endpoint and for the commands.
module Primordial.CompilerSpec
  ( spec_compilerCommands
  , spec_compilerFromSeed
  , spec_compilerInHost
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

import Primordial.Run ( command
                      , compilerModules
                      , runNode
                      , withTemporaryDir
                      )

primordial :: [[Char]] -> IO (ExitCode, Text, Text)
primordial = command "bin/primordial"

spec_compilerInHost :: Spec
spec_compilerInHost = describe "the compiler, in a thread of the host" $
  it "compiles, says what is wrong, and can be stopped" $ do
    r <- runNode "--test" ["--test-timeout=60000", "host/test/compiler/check.mjs"]
    void r `shouldBe` Right ()

spec_compilerFromSeed :: Spec
spec_compilerFromSeed = describe "the compiler made from the seed" $
  it "compiles itself to the same module, and has all that comes with it" $
    withTemporaryDir "primordial-tests-seed" $ \dir -> do
      primordial ["compiler", "-o", dir] >>= \(code, _, err) -> (code, err) `shouldBe` (ExitSuccess, "")
      primordial ["build", "compiler/Endpoint.prim", "-o", dir </> "again.wasm"] >>= \(code, _, err) -> (code, err) `shouldBe` (ExitSuccess, "")
      same <- (==) <$> BS.readFile (dir </> "compiler.wasm") <*> BS.readFile (dir </> "again.wasm")
      same `shouldBe` True
      names   <- compilerModules
      written <- T.lines <$> readFile (dir </> "names")
      written `shouldBe` names
      for_ names $ \n -> do
        there <- (==) <$> BS.readFile (dir </> cs n <> ".prim") <*> BS.readFile ("prelude/" <> cs n <> ".prim")
        (n, there) `shouldBe` (n, True)

spec_compilerCommands :: Spec
spec_compilerCommands = describe "the commands" $ do
  it "check and build programs of several files" $
    withTemporaryDir "primordial-tests-commands" $ \dir -> do
      let write name = BS.writeFile (dir </> name) . encodeUtf8 . T.unlines
      write "p.prim" ["import A", "x = A.y", "f _ = [x]"]
      write "A.prim" ["module A (y) where", "import B as C", "y = C.z"]
      write "B.prim" ["module B (z) where", "z = 1"]
      write "wrong.prim" ["import W", "x = W.y"]
      write "W.prim" ["module W (y) where", "y = 1 + 'c'"]
      write "old.prim" ["import A", "data T = One", "f One = 1"]
      write "new.prim" ["import A", "data T = One | Two", "f One = 1", "f _ = 2"]
      primordial ["check", dir </> "p.prim"] >>= (`shouldBe` (ExitSuccess, "ok\n", ""))
      primordial ["check", "--types", dir </> "p.prim"] >>= (`shouldBe` (ExitSuccess, "f : forall a. a -> [Int]\nx : Int\n", ""))
      (code, _, err) <- primordial ["check", dir </> "wrong.prim"]
      (code, T.isInfixOf "W.prim:2:" err) `shouldBe` (ExitFailure 1, True)
      (code2, _, err2) <- primordial ["build", dir </> "new.prim", "--since", dir </> "old.prim"]
      (code2, T.isInfixOf "new.prim:4:1: error:" err2) `shouldBe` (ExitFailure 1, True)
      primordial ["build", dir </> "p.prim"] >>= \(code3, _, err3) -> (code3, err3) `shouldBe` (ExitSuccess, "")
      BS.take 4 <$> BS.readFile (dir </> "p.wasm") >>= (`shouldBe` "\0asm")

  it "say what is wrong with a command line" $
    for_ [ (["bake"], "there is no command 'bake'"), (["check"], "it has to be: primordial check FILE"), (["check", "a", "--fast"], "--fast")
         , (["run", "a"], "it needs --bindings") ] $ \(args, why) -> do
      (code, _, err) <- primordial args
      code `shouldBe` ExitFailure 2
      err `shouldSatisfy` T.isInfixOf why

  it "print a program back" $ do
    primordial ["parse", "examples/Shapes.prim"] >>= \(code, out, _) -> (code, T.isInfixOf "module Shapes (" out) `shouldBe` (ExitSuccess, True)
    primordial ["parse", "--ast", "examples/Shapes.prim"] >>= \(code, out, _) -> (code, T.isPrefixOf "[Module (Just (Header " out) `shouldBe` (ExitSuccess, True)
