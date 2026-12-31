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
                           , eitherReader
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
                                , compileProgramSince
                                , parseOld
                                , parseWithPrelude
                                )
import Primordial.Host          ( withHostDir )
import Primordial.Join          ( joinProgram )
import Primordial.SelfHosted    ( Outcome(..)
                                , Wanted(..)
                                , compileFiles
                                , writeCompiler
                                )
import Primordial.Syntax.Files  ( Files )
import Primordial.Syntax.Pretty ( renderModules )
import Primordial.Typecheck      ( renderScheme )

data Cmd
  = Build FilePath (Maybe FilePath) AsProgram Since With
  | Check FilePath ShowTypes Since With
  | Compiler FilePath
  | Run FilePath FilePath StartFrom With
  | Docs
  | Parse FilePath DumpAst
  | Serve FilePath FilePath Port Address StartFrom With
  | Show
  deriving (Show)

-- | Insist on the entry points the host needs.
type AsProgram = Bool

-- | The source that a program was made from, to compare it with.
type Since = Maybe FilePath

-- | Which compiler to use: v0, which is this executable, the one that is written in the language
-- itself, or both, to compare them. Then the one in the language counts.
data With = Both | V0 | Own
  deriving (Show)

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
  <*> withP

withP :: Parser With
withP = option (eitherReader which) (long "with" <> metavar "COMPILER" <> value Both
  <> help "own, the one that is written in the language itself; v0; or both (default): use what own makes, and compare it with v0")
  where
    which = \case
      "both" -> Right Both
      "v0"   -> Right V0
      "own"  -> Right Own
      _      -> Left "it has to be both, v0 or own"

sinceP :: Parser Since
sinceP = optional (strOption (long "since" <> metavar "OLD"
  <> help "The version before this one: catch-alls must not take in constructors that it didn't have"))

runP :: Parser Cmd
runP = Run
  <$> strArgument (metavar "FILE")
  <*> bindingsP
  <*> startFromP
  <*> withP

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
  <*> withP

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
  <*> withP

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
  Build file out asProgram since with -> do
    (bytes, _) <- compiled with (if asProgram then AProgram else AnyModule) file since
    let target = fromMaybe (dropExtension file <> ".wasm") out
    BS.writeFile target bytes
    putText ("wrote " <> cs target)
  Check file showTypes since with -> outcome with Types file since >>= \case
    Typed types | showTypes -> for_ types putText
    result                  -> void (accepted result) >> putText "ok"
  Compiler dir -> do
    writeCompiler dir
    putText ("wrote " <> cs (dir </> "compiler.wasm"))
  Run file bindings start with -> runHost with "main.mjs" file bindings (startArgs start)
  Docs -> putText "Coming soon, perhaps?  We shall see."
  Parse file dumpAst -> do
    (files, src) <- readProgram file
    ms           <- either die pure (parseWithPrelude files src)
    if dumpAst
      then for_ ms (putText . show)
      else putStr (renderModules ms)
  Serve file bindings port address start with ->
    runHost with "serve.mjs" file bindings (["--port", show port, "--listen", address] <> startArgs start)
  Show -> putText "Showing the application"

-- | The host's arguments for the version to start from.
startArgs :: StartFrom -> [[Char]]
startArgs = \case
  FromLatest    -> []
  FromVersion n -> ["--version", show n]
  FromFile      -> ["--fresh"]

-- | Compile a program and pass it to one of the host's scripts, with the
-- bindings and more arguments. Exits when the script does.
runHost :: With -> FilePath -> FilePath -> FilePath -> [[Char]] -> IO ()
runHost with script file bindings args = do
  (bytes, src) <- compiled with AProgram file Nothing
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

-- | The module of a program and the text that it was made from, or exits with the errors.
compiled :: With -> Wanted -> FilePath -> Since -> IO (ByteString, Text)
compiled with wanted file since = outcome with wanted file since >>= accepted >>= \case
  Made bytes src -> pure (bytes, src)
  _              -> die "there is no module"

accepted :: Outcome -> IO Outcome
accepted = \case
  Rejected errs -> die errs
  Broken why    -> die ("the compiler failed: " <> why)
  result        -> pure result

outcome :: With -> Wanted -> FilePath -> Since -> IO Outcome
outcome with wanted file since = case with of
  V0  -> byV0 >>= noted
  Own -> byOwn >>= noted
  Both -> do
    -- Files that can't be read end this one, so there is nothing to compare then.
    ((v0, _), result@(own, _)) <- concurrently byV0 byOwn
    unless (agree own v0) (disagree own v0)
    noted result
  where
    byOwn = compileFiles wanted file since
    byV0  = compileWithV0 wanted file since
    noted (result, notes) = result <$ unless (T.null notes) (putErrText notes)
    -- The words of the errors aren't compared.
    agree (Rejected _) (Rejected _) = True
    agree a b                       = a == b
    disagree own v0 = putErrText . unwords $
      [ "the two compilers disagree about this program: the one written in the language itself", said own <> ", but v0", said v0 <> "."
      , "The one in the language counts. This is a mistake in primordial." ]
    said = \case
      Made bytes _ -> "made a module of " <> show (BS.length bytes) <> " bytes"
      Typed _      -> "found no errors"
      Rejected _   -> "found errors"
      Broken why   -> "failed (" <> why <> ")"

-- | Also gives what there is to say about the old version, as 'compileFiles' does.
compileWithV0 :: Wanted -> FilePath -> Since -> IO (Outcome, Text)
compileWithV0 wanted file since = do
  program <- joinedProgram file
  before  <- for since readOld
  case (program, before) of
    (Left err, _)                               -> pure (Rejected err, "")
    (_, Just (Left err)) | wanted == Types      -> pure (Rejected err, "")
    -- The language may have changed since then, which is no reason not to go on.
    (Right p, Just (Left err))                  -> (, "not compared with the old version, because it can't be read:\n" <> err) <$> judged p Nothing
    (Right p, _)                                -> (, "") <$> judged p (rightToMaybe =<< before)
  where
    judged (files, src) old = evaluate . either Rejected identity $ case wanted of
      AProgram  -> (`Made` src) <$> compileProgramSince old files src
      AnyModule -> (`Made` src) <$> compileModuleSince old files src
      Types     -> Typed . map (\(name, t) -> name <> " : " <> renderScheme t) . checkedDefinitions <$> checkProgramSince old files src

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
