{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}

-- | The whole pipeline from source text to checked syntax and to a WASM
-- module: parse, add the prelude, scope check, type check, exhaustiveness
-- check, then code generation.
module Primordial.Compile
  ( Checked(..)
  , checkProgram
  , compileProgram
  , preludeSource
  ) where

import Primordial.Prelude hiding ( TypeError )

import Data.FileEmbed ( embedFile )

import qualified Data.Set as Set

import Primordial.Codegen.Desugar ( desugarModule )
import Primordial.Codegen.Wasm    ( lowerProgram )
import Primordial.Syntax          ( parseProgram
                                  , renderSyntaxError
                                  )
import Primordial.Syntax.AST
import Primordial.Syntax.Scope    ( builtinScope
                                  , checkModule
                                  , renderScopeErrors
                                  )
import Primordial.Typecheck       ( Scheme
                                  , checkExhaustive
                                  , renderExhaustiveErrors
                                  , renderTypeErrors
                                  , typeCheck
                                  )

-- | The prelude's source text.
preludeSource :: Text
preludeSource = either (panic . show) identity (decodeUtf8' $(embedFile "prelude/Prelude.prim"))

-- | A program that passed every check.
data Checked = Checked
  { checkedModule  :: Module               -- ^ prelude and program together
  , checkedUser    :: Set Name             -- ^ the names the program itself defines
  , checkedPrelude :: Set Name             -- ^ the prelude names the program didn't replace
  , checkedTypes   :: Map Name Scheme
  }

-- | Everything a module defines at top level: values, types and constructors.
definedNames :: [Decl] -> Set Name
definedNames ds = Set.fromList $ concat
  [ case d of
      DFun _ n _       -> [n]
      DSig _ ns _      -> ns
      DData _ n _ cons -> n : [ c | ConDecl _ c _ <- cons ]
      DType _ n _ _    -> [n]
      DFixity _ _ ns   -> ns
  | d <- ds ]

-- | The prelude's declarations without anything the program redefines.
withoutShadowed :: Set Name -> [Decl] -> [Decl]
withoutShadowed user = mapMaybe $ \case
  DFun s n clauses | n `Set.member` user -> Nothing
              | otherwise           -> Just (DFun s n clauses)
  DSig s ns t -> case filter (`Set.notMember` user) ns of
    []  -> Nothing
    ns' -> Just (DSig s ns' t)
  d@(DData _ n _ cons)
    | any (`Set.member` user) (n : [ c | ConDecl _ c _ <- cons ]) -> Nothing
    | otherwise -> Just d
  d@(DType _ n _ _) | n `Set.member` user -> Nothing
                    | otherwise           -> Just d
  DFixity s f ns -> case filter (`Set.notMember` user) ns of
    []  -> Nothing
    ns' -> Just (DFixity s f ns')

-- | Parse and check a program, with the prelude in scope. Errors come back
-- rendered, in the order the checks run.
checkProgram :: FilePath -> Text -> Either Text Checked
checkProgram file src = do
  Module userDs <- first (renderSyntaxError file) (parseProgram file src)
  Module preDs  <- first (renderSyntaxError "Prelude.prim") (parseProgram "Prelude.prim" preludeSource)
  let user    = definedNames userDs
      preDs'  = withoutShadowed user preDs
      m       = Module (preDs' <> userDs)
  case checkModule builtinScope m of
    []   -> pure ()
    errs -> Left (renderScopeErrors file errs)
  types <- first (renderTypeErrors file) (typeCheck m)
  case checkExhaustive m of
    []   -> pure ()
    errs -> Left (renderExhaustiveErrors file errs)
  pure Checked
    { checkedModule  = m
    , checkedUser    = user
    , checkedPrelude = definedNames preDs'
    , checkedTypes   = types
    }

-- | Compile a program to a WASM module, exporting @main@ and the prelude's
-- entry points.
compileProgram :: FilePath -> Text -> Either Text ByteString
compileProgram file src = do
  c <- checkProgram file src
  let special = Set.fromList [ Name "&&", Name "||", Name "otherwise" ] `Set.intersection` checkedPrelude c
  prog <- desugarModule special (checkedModule c)
  lowerProgram ["main", "rootResolver"] prog
