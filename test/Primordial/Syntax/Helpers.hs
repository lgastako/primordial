{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Shared helpers for syntax tests: parse, resolve fixities, and render back
-- to (fully parenthesised) source, so expectations read like source code.
module Primordial.Syntax.Helpers
  ( exprAs
  , moduleAs
  , patAs
  , programOf
  ) where

import Primordial.Prelude

import Text.Megaparsec ( errorBundlePretty )

import Primordial.Syntax        ( parseProgram
                                , renderSyntaxError
                                )
import Primordial.Syntax.AST    ( Module )
import Primordial.Syntax.Fixity ( defaultFixities
                                , resolveExpr
                                , resolvePat
                                )
import Primordial.Syntax.Parser ( parseExpr
                                , parsePat
                                )
import Primordial.Syntax.Pretty ( prettyExpr
                                , prettyPat
                                , render
                                , renderModule
                                )

-- | Parse and resolve an expression, then render it; errors as text.
exprAs :: Text -> Either Text Text
exprAs src = do
  e  <- first (cs . errorBundlePretty) (parseExpr "<test>" src)
  e' <- first show (resolveExpr defaultFixities e)
  pure (render (prettyExpr e'))

patAs :: Text -> Either Text Text
patAs src = do
  p  <- first (cs . errorBundlePretty) (parsePat "<test>" src)
  p' <- first show (resolvePat defaultFixities p)
  pure (render (prettyPat p'))

programOf :: Text -> Either Text Module
programOf = first (renderSyntaxError "<test>") . parseProgram "<test>"

moduleAs :: Text -> Either Text Text
moduleAs = map renderModule . programOf
