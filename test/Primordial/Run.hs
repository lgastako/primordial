{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Compile a program with the compiler in the language itself and run it under Node.
module Primordial.Run
  ( command
  , runMain
  , runMainInStack
  , runMainInside
  , runProgram
  , runProgramInside
  , runProgramWith
  , runNode
  , v0
  , withTemporaryDir
  , withWasm
  ) where

import Primordial.Prelude

import Data.UUID.V4        ( nextRandom )
import System.Directory    ( createDirectoryIfMissing
                           , getTemporaryDirectory
                           , removeDirectoryRecursive
                           , removeFile
                           )
import System.Environment  ( getEnvironment
                           , getExecutablePath
                           )
import System.FilePath     ( takeDirectory
                           , (</>)
                           )
import System.IO.Unsafe    ( unsafePerformIO )
import System.Process      ( CreateProcess(..)
                           , proc
                           , readCreateProcessWithExitCode
                           , readProcess
                           )

import qualified Data.ByteString as BS
import qualified Data.Text       as T

import Primordial.Own ( Prelude'(..)
                      , compileModule
                      , compileModuleWith
                      , compileProgram
                      , compileProgramWith
                      )

-- | Compile a program, write the module to a temporary file, and pass its
-- path to the action; the file is removed afterwards.
withWasm :: (FilePath -> Text -> Either Text ByteString)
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
  (code, out, err) <- command [] "node" (script : args)
  pure $ if code == ExitSuccess
    then Right (T.strip out)
    else Left (T.strip err)

-- | Run a program, with more environment variables, and get its exit code, output and errors. What it runs of ours uses the v0 that was
-- built with the tests.
command :: [([Char], [Char])] -> FilePath -> [[Char]] -> IO (ExitCode, Text, Text)
command variables exe args = do
  _       <- evaluate madeCompiler
  haskell <- v0
  here    <- getEnvironment
  let more = variables <> [ ("PRIMORDIAL_V0", haskell) | "PRIMORDIAL_V0" `notElem` map fst variables ]
  (\(code, out, err) -> (code, cs out, cs err))
    <$> readCreateProcessWithExitCode (proc exe args) { env = Just (more <> filter ((`notElem` map fst more) . fst) here) } ""

-- | Where the compiler is that is made from its source. Making it first keeps commands from saying that they do.
madeCompiler :: [Char]
madeCompiler = unsafePerformIO $
  readProcess "node" ["--input-type=module", "-e", "import { madeCompiler } from './host/made.mjs'; console.log(await madeCompiler(() => {}))"] ""
{-# NOINLINE madeCompiler #-}

-- | The compiler in Haskell, as an executable.
v0 :: IO FilePath
v0 = getExecutablePath <&> \path -> takeDirectory (takeDirectory path) </> "primordial-v0" </> "primordial-v0"

-- | A new temporary directory, whose name begins like this, for as long as the action runs.
withTemporaryDir :: [Char] -> (FilePath -> IO a) -> IO a
withTemporaryDir prefix act = do
  tmp  <- getTemporaryDirectory
  name <- show <$> nextRandom
  let dir = tmp </> (prefix <> "-" <> name)
  createDirectoryIfMissing True dir
  act dir `finally` removeDirectoryRecursive dir

-- | Compile a program and show the value of its @main@ (integers, strings
-- and @[tag, fields...]@ for constructors).
runMain :: Text -> IO (Either Text Text)
runMain = runMainWith compileModule []

-- | The same for a program that can use what is private in the prelude.
runMainInside :: Text -> IO (Either Text Text)
runMainInside = runMainWith (compileModuleWith Open) []

-- | The same, with a stack of this many megabytes.
runMainInStack :: Int -> Text -> IO (Either Text Text)
runMainInStack mb = runMainWith compileModule [show mb]

runMainWith :: (FilePath -> Text -> Either Text ByteString) -> [[Char]] -> Text -> IO (Either Text Text)
runMainWith compile args src =
  join . first identity <$> withWasm compile src (\p -> runNode "host/show.mjs" (p : args))

-- | Compile a program and run it under the host with the given bindings
-- (JSON), returning what it printed.
runProgram :: Text -> Text -> IO (Either Text Text)
runProgram = runProgramWith []

-- | The same for a program that can use what is private in the prelude, so that it can
-- ask the host for things that no real program can.
runProgramInside :: Text -> Text -> IO (Either Text Text)
runProgramInside = runCompiled (compileProgramWith Open) []

-- | 'runProgram' with more arguments for the host.
runProgramWith :: [[Char]] -> Text -> Text -> IO (Either Text Text)
runProgramWith = runCompiled compileProgram

runCompiled :: (FilePath -> Text -> Either Text ByteString) -> [[Char]] -> Text -> Text -> IO (Either Text Text)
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
