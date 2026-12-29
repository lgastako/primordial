{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The type checker's public face: a scope-checked module in, the types of
-- its top-level definitions (or all the errors found) out; then, on a
-- well-typed module, the exhaustiveness check.
module Primordial.Typecheck
  ( ExhaustiveError(..)
  , Old
  , Scheme
  , TypeError(..)
  , checkExhaustive
  , checkNewConstructors
  , oldVersion
  , renderExhaustiveErrors
  , renderScheme
  , renderTypeErrors
  , typeCheck
  , typeCheckModule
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
import Primordial.Typecheck.NewConstructors ( Old
                                            , checkNewConstructors
                                            , oldVersion
                                            )
import Primordial.Typecheck.Deriving ( tidySpan )
import Primordial.Typecheck.Elaborate ( elaborate )
import Primordial.Typecheck.Types  ( Scheme
                                   , renderScheme
                                   )

-- | Infer the type of every top-level definition. Errors come back in source
-- order. The input should have passed the scope check; without it, an unbound
-- name is reported as an error here too, but less helpfully.
typeCheck :: Module -> Either [TypeError] (Map Name Scheme)
typeCheck = map fst . typeCheckModule

-- | Also gives the module with what depends on types made explicit, which the passes
-- after this need: see "Primordial.Typecheck.Elaborate".
typeCheckModule :: Module -> Either [TypeError] (Map Name Scheme, Module)
typeCheckModule m = case runInfer (inferModule m) of
  (Right schemes, [], evidence) -> Right (schemes, elaborate evidence m)
  (Right _, errs, _)          -> Left (sorted errs)
  (Left e, errs, _)           -> Left (sorted (errs <> [e]))
  where
    -- A mistake in a type synonym is found again wherever the synonym is used.
    sorted = sortOn (\(TypeError s _) -> spanStart s)  . ordNub . map (\(TypeError s e) -> TypeError (tidySpan s) e)

-- | One error per entry, like a compiler: @file:line:col: error:@.
renderTypeErrors :: Files -> [TypeError] -> Text
renderTypeErrors files = T.concat . map render
  where
    render (TypeError s msg) = renderError files s (T.replace "\n" "\n  " msg)
