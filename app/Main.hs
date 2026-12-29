{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE NoImplicitPrelude   #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}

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

import System.Directory ( getTemporaryDirectory
                        , removeFile
                        )
import System.Environment ( getExecutablePath
                          , setEnv
                          )
import System.FilePath  ( dropExtension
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
import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set

import Primordial.Compile       ( Checked( checkedTypes, checkedUser )
                                , checkProgram
                                , compileModule
                                , compileProgram
                                )
import Primordial.Host         ( withHostDir )
import Primordial.Syntax        ( parseProgram
                                , renderSyntaxError
                                )
import Primordial.Syntax.AST    ( Module
                                , Name( Name )
                                )
import Primordial.Syntax.Pretty ( renderModule )
import Primordial.Typecheck      ( renderScheme )

data Cmd
  = Build FilePath (Maybe FilePath) AsProgram
  | Check FilePath ShowTypes
  | Run FilePath FilePath StartFrom
  | Docs
  | Parse FilePath DumpAst
  | Serve FilePath FilePath Port Address StartFrom
  | Show
  deriving (Show)

-- | Insist on the entry points the host needs.
type AsProgram = Bool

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
  Build file out asProgram -> do
    src <- readSource file
    bytes <- either die pure ((if asProgram then compileProgram else compileModule) file src)
    let target = fromMaybe (dropExtension file <> ".wasm") out
    BS.writeFile target bytes
    putText ("wrote " <> cs target)
  Check file showTypes -> do
    src     <- readSource file
    checked <- either die pure (checkProgram file src)
    if showTypes
      then for_ (Map.toList (checkedTypes checked)) $ \(n@(Name name), scheme) ->
        when (n `Set.member` checkedUser checked) $
          putText (name <> " : " <> renderScheme scheme)
      else putText "ok"
  Run file bindings start -> runHost "main.mjs" file bindings (startArgs start)
  Docs -> putText "Coming soon, perhaps?  We shall see."
  Parse file dumpAst -> do
    m <- loadModule file
    if dumpAst
      then putText (show m)
      else putStr (renderModule m)
  Serve file bindings port address start ->
    runHost "serve.mjs" file bindings (["--port", show port, "--listen", address] <> startArgs start)
  Show -> putText "Showing the application"

-- | Read and parse a source file, or exit with the error.
loadModule :: FilePath -> IO Module
loadModule file = do
  src <- readSource file
  either (die . renderSyntaxError file) pure (parseProgram file src)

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
  src   <- readSource file
  bytes <- either die pure (compileProgram file src)
  tmp   <- getTemporaryDirectory
  uuid  <- UUID.nextRandom
  let wasm = tmp </> ("primordial-" <> UUID.toString uuid <> ".wasm")
  BS.writeFile wasm bytes
  code <- withHostDir (\dir -> runNode (dir </> script) ([wasm, "--bindings", bindings, "--source", file] <> args))
            `finally` removeFile wasm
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

-- | Source files are an untrusted boundary: decode strictly.
readSource :: FilePath -> IO Text
readSource file = do
  bytes <- BS.readFile file
  either (die . (("not valid UTF-8: " <>) . show)) pure (decodeUtf8' bytes)
