{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The front end's public face: source text in, a fixity-resolved 'Module'
-- out.
module Primordial.Syntax
  ( SyntaxError(..)
  , parseProgram
  , renderSyntaxError
  ) where

import Primordial.Prelude

import Text.Megaparsec ( errorBundlePretty )

import Primordial.Syntax.AST    ( Module
                                , Pos( Pos )
                                , Span( Span )
                                )
import Primordial.Syntax.Fixity ( FixityError( FixityError )
                                , resolveModule
                                )
import Primordial.Syntax.Lexer  ( ParseError )
import Primordial.Syntax.Parser ( parseModule )

data SyntaxError
  = ParseFailure ParseError
  | FixityFailure FixityError
  deriving (Eq, Show)

parseProgram :: FilePath -> Text -> Either SyntaxError Module
parseProgram file src = do
  m <- first ParseFailure (parseModule file src)
  first FixityFailure (resolveModule m)

renderSyntaxError :: FilePath -> SyntaxError -> Text
renderSyntaxError file = \case
  ParseFailure bundle ->
    cs (errorBundlePretty bundle)
  FixityFailure (FixityError (Span (Pos line col) _) msg) ->
    cs file <> ":" <> show line <> ":" <> show col <> ": error:\n  " <> msg <> "\n"
