{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Main ( main ) where

import Primordial.Prelude

import Options.Applicative ( Parser
                           , ParserInfo
                           , auto
                           , command
                           , execParser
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
                           , switch
                           , value
                           )

import qualified Data.ByteString as BS

import Primordial.Syntax        ( parseProgram
                                , renderSyntaxError
                                )
import Primordial.Syntax.AST    ( Module )
import Primordial.Syntax.Pretty ( renderModule )
import Primordial.Syntax.Scope  ( builtinScope
                                , checkModule
                                , renderScopeErrors
                                )

data Cmd
  = Check FilePath
  | Docs
  | Parse FilePath DumpAst
  | Serve Port
  | Show
  deriving (Show)

-- | Print the raw syntax tree instead of re-rendered source.
type DumpAst = Bool

type Port = Int

main :: IO ()
main = execParser cmdInfoP >>= run

cmdInfoP :: ParserInfo Cmd
cmdInfoP = info
  (cmdP <**> helper)
  (fullDesc <> progDesc "A CLI for the application")

cmdP :: Parser Cmd
cmdP = hsubparser . mconcat $
  [ command "check" (checkP
      `withInfo` "Check a source file: syntax and scope")
  , command "docs"  (docsP
      `withInfo` "Show the documentation")
  , command "parse" (parseP
      `withInfo` "Parse a source file and print it back, fixity-resolved")
  , command "serve" (serveP
      `withInfo` "Serve the application on the given port")
  , command "show"  (showP
      `withInfo` "Show the application")
  ]
  where
    withInfo :: Parser a -> Text -> ParserInfo a
    withInfo p desc = info p (progDesc . cs $ desc)

checkP :: Parser Cmd
checkP = Check <$> strArgument (metavar "FILE")

docsP :: Parser Cmd
docsP = pure Docs

parseP :: Parser Cmd
parseP = Parse
  <$> strArgument (metavar "FILE")
  <*> switch (long "ast" <> help "Print the syntax tree instead of source")

serveP :: Parser Cmd
serveP = Serve <$> portP

showP :: Parser Cmd
showP = pure Show

portP :: Parser Port
portP = option auto . mconcat $
  [ long "port"
  , short 'p'
  , help "The port to serve the application on"
  , value 8080
  ]

run :: Cmd -> IO ()
run = \case
  Check file -> do
    m <- loadModule file
    case checkModule builtinScope m of
      []   -> putText "ok"
      errs -> die (renderScopeErrors file errs)
  Docs -> putText "Coming soon, perhaps?  We shall see."
  Parse file dumpAst -> do
    m <- loadModule file
    if dumpAst
      then putText (show m)
      else putStr (renderModule m)
  Serve port -> putText $ "Serving on port " <> show port
  Show -> putText "Showing the application"

-- | Read and parse a source file, or exit with the error.
loadModule :: FilePath -> IO Module
loadModule file = do
  -- Source files are an untrusted boundary: decode strictly.
  bytes <- BS.readFile file
  src   <- either (die . (("not valid UTF-8: " <>) . show)) pure (decodeUtf8' bytes)
  either (die . renderSyntaxError file) pure (parseProgram file src)
