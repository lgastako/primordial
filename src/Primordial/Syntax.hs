{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The front end's public face: source text in, a fixity-resolved 'Module'
-- out.
module Primordial.Syntax
  ( SyntaxError(..)
  , fixProgram
  , parseFlat
  , parseProgram
  , renderSyntaxError
  ) where

import Primordial.Prelude

import Text.Megaparsec ( errorBundlePretty )

import Primordial.Syntax.AST    ( Module
                                , Pos( Pos )
                                , Span( Span )
                                )
import Primordial.Syntax.Fixity ( FixityEnv
                                , FixityError( FixityError )
                                , defaultFixities
                                , resolveModule
                                )
import Primordial.Syntax.Lexer  ( ParseError )
import Primordial.Syntax.Parser ( parseModule )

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

fixProgram :: FixityEnv -> Module -> Either SyntaxError Module
fixProgram env = first FixityFailure . resolveModule env

renderSyntaxError :: FilePath -> SyntaxError -> Text
renderSyntaxError file = \case
  ParseFailure bundle ->
    cs (errorBundlePretty bundle)
  FixityFailure (FixityError (Span (Pos line col) _) msg) ->
    cs file <> ":" <> show line <> ":" <> show col <> ": error:\n  " <> msg <> "\n"
