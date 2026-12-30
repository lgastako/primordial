{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE NoImplicitPrelude   #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections       #-}

module Main ( main ) where

import Primordial.Prelude

import Options.Applicative ( Parser
                           , ParserInfo
                           , auto
                           , command
                           , execParser
                           , flag'
                           , fullDesc
                           , help
                           , helper
                           , hsubparser
                           , info
                           , long
                           , metavar
                           , option
                           , progDesc
                           , short
                           , strArgument
                           , strOption
                           , switch
                           , value
                           )

import System.Directory ( doesFileExist
                        , getTemporaryDirectory
                        , listDirectory
                        , removeFile
                        )
import System.Environment ( getExecutablePath
                          , setEnv
                          )
import System.FilePath  ( dropExtension
                        , takeDirectory
                        , takeFileName
                        , (</>)
                        )
import System.Process   ( proc
                        , readProcess
                        , waitForProcess
                        , withCreateProcess
                        )

import qualified Data.UUID    as UUID
import qualified Data.UUID.V4 as UUID

import qualified Data.ByteString as BS
import qualified Data.Text       as T

import Primordial.Compile       ( Old
                                , checkProgramSince
                                , checkedDefinitions
                                , compileModuleSince
                                , compileProgram
                                , compileProgramSince
                                , parseOld
                                , parseWithPrelude
                                )
import Primordial.Host          ( withHostDir )
import Primordial.Join          ( joinProgram )
import Primordial.SelfHosted    ( writeCompiler )
import Primordial.Syntax.Files  ( Files )
import Primordial.Syntax.Pretty ( renderModules )
import Primordial.Typecheck      ( renderScheme )

data Cmd
  = Build FilePath (Maybe FilePath) AsProgram Since
  | Check FilePath ShowTypes Since
  | Compiler FilePath
  | Run FilePath FilePath StartFrom
  | Docs
  | Parse FilePath DumpAst
  | Serve FilePath FilePath Port Address StartFrom
  | Show
  deriving (Show)

-- | Insist on the entry points the host needs.
type AsProgram = Bool

-- | The source that a program was made from, to compare it with.
type Since = Maybe FilePath

-- | Which version of a program to start, if versions of it have been kept.
data StartFrom
  = FromLatest
  | FromVersion Int
  | FromFile
  deriving (Show)

-- | Print the raw syntax tree instead of re-rendered source.
type DumpAst = Bool

-- | Print the inferred type of every top-level definition.
type ShowTypes = Bool

type Port = Int

-- | The network address to listen on.
type Address = [Char]

main :: IO ()
main = execParser cmdInfoP >>= run

cmdInfoP :: ParserInfo Cmd
cmdInfoP = info
  (cmdP <**> helper)
  (fullDesc <> progDesc "A CLI for the application")

cmdP :: Parser Cmd
cmdP = hsubparser . mconcat $
  [ command "build" (buildP
      `withInfo` "Compile a source file to a WebAssembly module")
  , command "check" (checkP
      `withInfo` "Check a source file: syntax, scope and types")
  , command "compiler" (compilerP
      `withInfo` "Write the compiler that is written in the language itself, as a module")
  , command "docs"  (docsP
      `withInfo` "Show the documentation")
  , command "parse" (parseP
      `withInfo` "Parse a source file and print it back, fixity-resolved")
  , command "run"   (runP
      `withInfo` "Compile a program and run it with the given bindings")
  , command "serve" (serveP
      `withInfo` "Compile a program and serve it, to run in a browser")
  , command "show"  (showP
      `withInfo` "Show the application")
  ]
  where
    withInfo :: Parser a -> Text -> ParserInfo a
    withInfo p desc = info p (progDesc . cs $ desc)

buildP :: Parser Cmd
buildP = Build
  <$> strArgument (metavar "FILE")
  <*> optional (strOption (long "output" <> short 'o' <> metavar "OUT"
                           <> help "Where to write the module (default: FILE with .wasm)"))
  <*> switch (long "program" <> help "Require a main (and resume) that the host can run")
  <*> sinceP

sinceP :: Parser Since
sinceP = optional (strOption (long "since" <> metavar "OLD"
  <> help "The version before this one: catch-alls must not take in constructors that it didn't have"))

runP :: Parser Cmd
runP = Run
  <$> strArgument (metavar "FILE")
  <*> bindingsP
  <*> startFromP

bindingsP :: Parser FilePath
bindingsP = strOption (long "bindings" <> short 'b' <> metavar "BINDINGS"
  <> help "JSON file mapping endpoint names to real resources")

startFromP :: Parser StartFrom
startFromP = version <|> fresh <|> pure FromLatest
  where
    version = FromVersion <$> option auto (long "version" <> metavar "N"
      <> help "Start from this version of the program and make it the latest")
    fresh = flag' FromFile (long "fresh"
      <> help "Start from FILE, even if the program has changed itself since")

checkP :: Parser Cmd
checkP = Check
  <$> strArgument (metavar "FILE")
  <*> switch (long "types" <> help "Print the inferred type of each top-level definition")
  <*> sinceP

compilerP :: Parser Cmd
compilerP = Compiler
  <$> strOption (long "output" <> short 'o' <> metavar "DIR"
                 <> help "The directory to write it to, with the sources of the prelude and the libraries")

docsP :: Parser Cmd
docsP = pure Docs

parseP :: Parser Cmd
parseP = Parse
  <$> strArgument (metavar "FILE")
  <*> switch (long "ast" <> help "Print the syntax tree instead of source")

serveP :: Parser Cmd
serveP = Serve
  <$> strArgument (metavar "FILE")
  <*> bindingsP
  <*> portP
  <*> addressP
  <*> startFromP

showP :: Parser Cmd
showP = pure Show

portP :: Parser Port
portP = option auto . mconcat $
  [ long "port"
  , short 'p'
  , metavar "PORT"
  , help "The port to serve the program on (default: 8080; 0 for any that is free)"
  , value 8080
  ]

addressP :: Parser Address
addressP = strOption . mconcat $
  [ long "listen"
  , metavar "ADDRESS"
  , help "The address to listen on (default: 127.0.0.1; 0.0.0.0 in a container with a published port)"
  , value "127.0.0.1"
  ]

run :: Cmd -> IO ()
run = \case
  Build file out asProgram since -> do
    (files, src) <- readProgram file
    old   <- join <$> for since (readOld >=> \case
      -- The language may have changed since then, which is no reason not to go on.
      Left err -> Nothing <$ putErrText ("not compared with the old version, because it can't be read:\n" <> err)
      Right o  -> pure (Just o))
    bytes <- either die pure ((if asProgram then compileProgramSince else compileModuleSince) old files src)
    let target = fromMaybe (dropExtension file <> ".wasm") out
    BS.writeFile target bytes
    putText ("wrote " <> cs target)
  Check file showTypes since -> do
    (files, src) <- readProgram file
    old          <- for since (readOld >=> either die pure)
    checked      <- either die pure (checkProgramSince old files src)
    if showTypes
      then for_ (checkedDefinitions checked) $ \(name, scheme) ->
        putText (name <> " : " <> renderScheme scheme)
      else putText "ok"
  Compiler dir -> do
    writeCompiler dir >>= either die pure
    putText ("wrote " <> cs (dir </> "compiler.wasm"))
  Run file bindings start -> runHost "main.mjs" file bindings (startArgs start)
  Docs -> putText "Coming soon, perhaps?  We shall see."
  Parse file dumpAst -> do
    (files, src) <- readProgram file
    ms           <- either die pure (parseWithPrelude files src)
    if dumpAst
      then for_ ms (putText . show)
      else putStr (renderModules ms)
  Serve file bindings port address start ->
    runHost "serve.mjs" file bindings (["--port", show port, "--listen", address] <> startArgs start)
  Show -> putText "Showing the application"

-- | The host's arguments for the version to start from.
startArgs :: StartFrom -> [[Char]]
startArgs = \case
  FromLatest    -> []
  FromVersion n -> ["--version", show n]
  FromFile      -> ["--fresh"]

-- | Compile a program and pass it to one of the host's scripts, with the
-- bindings and more arguments. Exits when the script does.
runHost :: FilePath -> FilePath -> FilePath -> [[Char]] -> IO ()
runHost script file bindings args = do
  (files, src) <- readProgram file
  bytes        <- either die pure (compileProgram files src)
  tmp          <- getTemporaryDirectory
  uuid         <- UUID.nextRandom
  -- The source is what was compiled: the files of all modules, joined.
  let wasm   = tmp </> ("primordial-" <> UUID.toString uuid <> ".wasm")
      source = tmp </> ("primordial-" <> UUID.toString uuid <> ".prim")
      given  = [wasm, "--bindings", bindings, "--source", source, "--name", takeFileName file]
  code <- (do BS.writeFile wasm bytes
              BS.writeFile source (encodeUtf8 src)
              withHostDir (\dir -> runNode (dir </> script) (given <> args)))
            `finally` for_ [wasm, source] (\f -> whenM (doesFileExist f) (removeFile f))
  exitWith code

-- | Run a script under Node, with the terminal inherited. A missing node is
-- reported by 'requireNode'.
runNode :: FilePath -> [[Char]] -> IO ExitCode
runNode script args = do
  requireNode
  -- For the compiler endpoint: programs are compiled by this same executable.
  setEnv "PRIMORDIAL_COMPILER" =<< getExecutablePath
  -- An interrupt that only reaches this process has to end the script too.
  withCreateProcess (proc "node" (script : args)) $ \_ _ _ ph -> waitForProcess ph

-- | The generated WasmGC needs Node 22 or later; say so instead of letting
-- V8 fail with an opaque message.
requireNode :: IO ()
requireNode = do
  out <- readProcess "node" ["--version"] ""
    `catch` \(e :: IOException) ->
      die ("could not start node (version 22 or later is needed): " <> show e)
  let version = T.strip (cs out)
      digits  = T.unpack (T.takeWhile (/= '.') (T.dropWhile (== 'v') version))
      major   = readMaybe digits :: Maybe Int
  case major of
    Just n | n < 22 ->
      die ("node " <> version <> " is too old: primordial needs Node 22 or later (WasmGC)")
    _ -> pass

-- | Read a program with the modules it imports, which are in files next to it.
readProgram :: FilePath -> IO (Files, Text)
readProgram = joinedProgram >=> either die pure

-- | The same, or what is wrong with it: the files have to be parsed to find the modules.
joinedProgram :: FilePath -> IO (Either Text (Files, Text))
joinedProgram file = readSource file >>= joinProgram locate file
  where
    locate :: Text -> IO (Maybe (FilePath, Text))
    locate name = do
      let dir  = takeDirectory file
          path = dir </> cs name <> ".prim"
      -- Some file systems ignore case, but a program should be the same everywhere, and
      -- handlers.prim isn't the module Handlers.
      exists <- (&&) <$> doesFileExist path <*> ((takeFileName path `elem`) <$> listDirectory dir)
      if exists then Just . (path,) <$> readSource path else pure Nothing

readOld :: FilePath -> IO (Either Text Old)
readOld = map (>>= uncurry parseOld) . joinedProgram

-- | Source files are an untrusted boundary: decode strictly.
readSource :: FilePath -> IO Text
readSource file = do
  bytes <- BS.readFile file
  either (die . ((cs file <> ": not valid UTF-8: ") <>) . show) pure (decodeUtf8' bytes)
