{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections     #-}

-- | v0, the compiler in Haskell. It only checks the one that is written in the language itself: @bin/primordial@ and the
-- compiler endpoint run it and compare (@host/v0.mjs@).
module Main ( main ) where

import Primordial.Prelude

import Options.Applicative ( Parser
                           , ParserInfo
                           , command
                           , execParser
                           , fullDesc
                           , helper
                           , help
                           , hsubparser
                           , info
                           , long
                           , metavar
                           , progDesc
                           , short
                           , strArgument
                           , strOption
                           , switch
                           )
import System.Directory    ( doesFileExist
                           , listDirectory
                           )
import System.FilePath     ( takeDirectory
                           , takeFileName
                           , (</>)
                           )

import qualified Data.ByteString as BS

import Primordial.Compile          ( Old
                                   , checkProgramSince
                                   , checkedDefinitions
                                   , compileModuleSince
                                   , compileProgramSince
                                   , parseOld
                                   )
import Primordial.Join             ( joinProgram )
import Primordial.Syntax.Files     ( Files )
import Primordial.Typecheck.Types  ( renderScheme )

data Cmd
  = Build FilePath FilePath (Maybe FilePath) Bool Since
    -- ^ where the module and the text of all files go, and whether the host has to be able to run it
  | Check FilePath Bool Since
    -- ^ whether to print the types
  deriving (Show)

-- | The version that a program was made from.
type Since = Maybe FilePath

main :: IO ()
main = execParser cmdInfoP >>= run

cmdInfoP :: ParserInfo Cmd
cmdInfoP = info (cmdP <**> helper) (fullDesc <> progDesc "The compiler in Haskell, for comparing. The command to use is bin/primordial.")

cmdP :: Parser Cmd
cmdP = hsubparser . mconcat $
  [ command "build" (info buildP (progDesc "Compile a program to a WebAssembly module"))
  , command "check" (info checkP (progDesc "Check a program: syntax, scope and types"))
  ]

buildP :: Parser Cmd
buildP = Build
  <$> strArgument (metavar "FILE")
  <*> strOption (long "output" <> short 'o' <> metavar "OUT" <> help "Where to write the module")
  <*> optional (strOption (long "source" <> metavar "SOURCE" <> help "Where to write the text of all files together"))
  <*> switch (long "program" <> help "Require a main (and resume) that the host can run")
  <*> sinceP

checkP :: Parser Cmd
checkP = Check
  <$> strArgument (metavar "FILE")
  <*> switch (long "types" <> help "Print the inferred type of each top-level definition")
  <*> sinceP

sinceP :: Parser Since
sinceP = optional (strOption (long "since" <> metavar "OLD"
  <> help "The version before this one: catch-alls must not take in constructors that it didn't have"))

run :: Cmd -> IO ()
run = \case
  Build file out source asProgram since -> do
    (files, src) <- readProgram file
    old          <- readOld since
    bytes        <- either die pure ((if asProgram then compileProgramSince else compileModuleSince) old files src)
    BS.writeFile out bytes
    for_ source (`BS.writeFile` encodeUtf8 src)
  Check file showTypes since -> do
    (files, src) <- readProgram file
    old          <- traverse (joinedProgram >=> either die pure . (>>= uncurry parseOld)) since
    checked      <- either die pure (checkProgramSince old files src)
    if showTypes
      then for_ (checkedDefinitions checked) (\(name, t) -> putText (name <> " : " <> renderScheme t))
      else putText "ok"

-- | The language may have changed since then, which is no reason not to go on.
readOld :: Since -> IO (Maybe Old)
readOld = map (>>= rightToMaybe . (>>= uncurry parseOld)) . traverse joinedProgram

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

-- | Source files are an untrusted boundary: decode strictly.
readSource :: FilePath -> IO Text
readSource file = do
  bytes <- BS.readFile file
  either (die . ((cs file <> ": not valid UTF-8: ") <>) . show) pure (decodeUtf8' bytes)
