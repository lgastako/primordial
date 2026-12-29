{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Compile a program and run it under Node, for tests of the generated code.
module Primordial.Run
  ( runMain
  , runMainInStack
  , runMainInside
  , runProgram
  , runProgramInside
  , runProgramWith
  , runNode
  , withWasm
  ) where

import Primordial.Prelude

import Data.UUID.V4        ( nextRandom )
import System.Directory    ( createDirectoryIfMissing
                           , getTemporaryDirectory
                           , removeFile
                           )
import System.FilePath     ( (</>) )
import System.Process      ( readProcessWithExitCode )

import qualified Data.ByteString as BS
import qualified Data.Text       as T

import Primordial.Compile ( Access(..)
                          , compileModule
                          , compileModuleWith
                          , compileProgram
                          , compileProgramWith
                          )
import Primordial.Syntax.Files ( Files )

-- | Compile a program, write the module to a temporary file, and pass its
-- path to the action; the file is removed afterwards.
withWasm :: (Files -> Text -> Either Text ByteString)
         -> Text -> (FilePath -> IO a) -> IO (Either Text a)
withWasm compile src act = case compile "test.prim" src of
  Left err    -> pure (Left err)
  Right bytes -> do
    dir  <- (</> "primordial-tests") <$> getTemporaryDirectory
    createDirectoryIfMissing True dir
    name <- show <$> nextRandom
    let path = dir </> (name <> ".wasm")
    BS.writeFile path bytes
    r <- act path
    removeFile path
    pure (Right r)

-- | Run @node script args...@ from the repository root.
runNode :: FilePath -> [[Char]] -> IO (Either Text Text)
runNode script args = do
  (code, out, err) <- readProcessWithExitCode "node" (script : args) ""
  pure $ if code == ExitSuccess
    then Right (T.strip (cs out))
    else Left (T.strip (cs err))

-- | Compile a program and show the value of its @main@ (integers, strings
-- and @[tag, fields...]@ for constructors).
runMain :: Text -> IO (Either Text Text)
runMain = runMainWith compileModule []

-- | The same for a program that can use what is private in the prelude.
runMainInside :: Text -> IO (Either Text Text)
runMainInside = runMainWith (compileModuleWith Everything) []

-- | The same, with a stack of this many megabytes.
runMainInStack :: Int -> Text -> IO (Either Text Text)
runMainInStack mb = runMainWith compileModule [show mb]

runMainWith :: (Files -> Text -> Either Text ByteString) -> [[Char]] -> Text -> IO (Either Text Text)
runMainWith compile args src =
  join . first identity <$> withWasm compile src (\p -> runNode "host/show.mjs" (p : args))

-- | Compile a program and run it under the host with the given bindings
-- (JSON), returning what it printed.
runProgram :: Text -> Text -> IO (Either Text Text)
runProgram = runProgramWith []

-- | The same for a program that can use what is private in the prelude, so that it can
-- ask the host for things that no real program can.
runProgramInside :: Text -> Text -> IO (Either Text Text)
runProgramInside = runCompiled (compileProgramWith Everything) []

-- | 'runProgram' with more arguments for the host.
runProgramWith :: [[Char]] -> Text -> Text -> IO (Either Text Text)
runProgramWith = runCompiled compileProgram

runCompiled :: (Files -> Text -> Either Text ByteString) -> [[Char]] -> Text -> Text -> IO (Either Text Text)
runCompiled compile args src bindings = do
  dir  <- (</> "primordial-tests") <$> getTemporaryDirectory
  createDirectoryIfMissing True dir
  name <- show <$> nextRandom
  let bpath = dir </> (name <> ".json")
  BS.writeFile bpath (encodeUtf8 bindings)
  let spath = dir </> (name <> ".prim")
  BS.writeFile spath (encodeUtf8 src)
  r <- withWasm compile src $ \p ->
    runNode "host/main.mjs" ([p, "--bindings", bpath, "--source", spath] <> args)
  removeFile bpath
  removeFile spath
  pure (join (first identity r))
