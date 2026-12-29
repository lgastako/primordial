{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The type checker's public face: a scope-checked module in, the types of
-- its top-level definitions (or all the errors found) out; then, on a
-- well-typed module, the exhaustiveness check.
module Primordial.Typecheck
  ( ExhaustiveError(..)
  , Scheme
  , TypeError(..)
  , checkExhaustive
  , renderExhaustiveErrors
  , renderScheme
  , renderTypeErrors
  , typeCheck
  ) where

import Primordial.Prelude hiding ( TypeError )

import qualified Data.Text as T

import Primordial.Syntax.AST       ( Module
                                   , Name
                                   , Span( spanStart )
                                   )
import Primordial.Syntax.Files     ( Files
                                   , renderError
                                   )
import Primordial.Typecheck.Exhaustive ( ExhaustiveError( ExhaustiveError )
                                       , checkExhaustive
                                       , renderExhaustiveErrors
                                       )
import Primordial.Typecheck.Infer  ( inferModule )
import Primordial.Typecheck.Monad  ( TypeError( TypeError )
                                   , runInfer
                                   )
import Primordial.Typecheck.Types  ( Scheme
                                   , renderScheme
                                   )

-- | Infer the type of every top-level definition. Errors come back in source
-- order. The input should have passed the scope check; without it, an unbound
-- name is reported as an error here too, but less helpfully.
typeCheck :: Module -> Either [TypeError] (Map Name Scheme)
typeCheck m = case runInfer (inferModule m) of
  (Right schemes, [])   -> Right schemes
  (Right _, errs)       -> Left (sorted errs)
  (Left e, errs)        -> Left (sorted (errs <> [e]))
  where
    -- A mistake in a type synonym is found again wherever the synonym is used.
    sorted = sortOn (\(TypeError s _) -> spanStart s) . ordNub

-- | One error per entry, like a compiler: @file:line:col: error:@.
renderTypeErrors :: Files -> [TypeError] -> Text
renderTypeErrors files = T.concat . map render
  where
    render (TypeError s msg) = renderError files s (T.replace "\n" "\n  " msg)
