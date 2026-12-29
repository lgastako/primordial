{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The front end's public face: source text in, fixity-resolved 'Module's
-- out.
module Primordial.Syntax
  ( SyntaxError(..)
  , fixProgram
  , parseFlat
  , parseFlatModules
  , parseProgram
  , renderSyntaxError
  ) where

import Primordial.Prelude

import Text.Megaparsec ( errorBundlePretty )

import Primordial.Syntax.AST    ( Module
                                )
import Primordial.Syntax.Files  ( Files
                                , renderError
                                )
import Primordial.Syntax.Fixity ( FixityEnv
                                , FixityError( FixityError )
                                , defaultFixities
                                , resolveModule
                                )
import Primordial.Syntax.Lexer  ( ParseError )
import Primordial.Syntax.Parser ( parseModule
                                , parseModules
                                )

data SyntaxError
  = ParseFailure ParseError
  | FixityFailure FixityError
  deriving (Eq, Show)

-- | Parse a module that uses nothing but what is built in.
parseProgram :: FilePath -> Text -> Either SyntaxError Module
parseProgram file src = parseFlat file src >>= fixProgram defaultFixities

-- | Parse a module, leaving its operator sequences unresolved. What it imports
-- decides their fixities, for 'fixProgram'.
parseFlat :: FilePath -> Text -> Either SyntaxError Module
parseFlat file src = first ParseFailure (parseModule file src)

-- | The same for a text with any number of modules.
parseFlatModules :: FilePath -> Text -> Either SyntaxError (NonEmpty Module)
parseFlatModules file src = first ParseFailure (parseModules file src)

fixProgram :: FixityEnv -> Module -> Either SyntaxError Module
fixProgram env = first FixityFailure . resolveModule env

-- | A parse error has the name of the file that was given for parsing.
renderSyntaxError :: Files -> SyntaxError -> Text
renderSyntaxError files = \case
  ParseFailure bundle ->
    cs (errorBundlePretty bundle)
  FixityFailure (FixityError s msg) -> renderError files s msg
