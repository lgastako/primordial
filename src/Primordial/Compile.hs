{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedLabels  #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}

-- | The whole pipeline from source text to checked syntax and to a WASM
-- module: parse, resolve names and check the scope, for the prelude and the
-- program separately; then, for both together, type check, exhaustiveness check
-- and code generation.
module Primordial.Compile
  ( Checked(..)
  , checkProgram
  , checkedDefinitions
  , compileModule
  , compileProgram
  , parseWithPrelude
  , preludeSource
  ) where

import Primordial.Prelude hiding ( TypeError )

import Control.Lens   ( (%~) )
import Data.FileEmbed ( embedFile )

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set

import Primordial.Codegen.Desugar ( desugarModule
                                  , globalText
                                  )
import Primordial.Codegen.Wasm    ( lowerProgram )
import Primordial.Syntax          ( fixProgram
                                  , parseFlat
                                  , renderSyntaxError
                                  )
import Primordial.Syntax.AST
import Primordial.Syntax.Resolve  ( Exports(..)
                                  , applyImports
                                  , builtinExports
                                  , exportsOf
                                  , overriding
                                  , resolveNames
                                  , scopeOf
                                  , without
                                  )
import Primordial.Syntax.Scope    ( ScopeError( ScopeError )
                                  , checkModule
                                  , renderScopeErrors
                                  )
import Primordial.Typecheck       ( Scheme
                                  , checkExhaustive
                                  , renderExhaustiveErrors
                                  , renderScheme
                                  , renderTypeErrors
                                  , typeCheck
                                  )

-- | The prelude's source text.
preludeSource :: Text
preludeSource = either (panic . show) identity (decodeUtf8' $(embedFile "prelude/Prelude.prim"))

-- | A program that passed every check.
data Checked = Checked
  { checkedModule  :: Module               -- ^ prelude and program together
  , checkedPrelude :: Exports              -- ^ what every program can import
  , checkedTypes   :: Map Name Scheme
  }

-- | Fix the operators of a parsed module and resolve its names, given what it can
-- import, and check its scope. Errors come back rendered.
resolveModule :: Text -> FilePath -> Exports -> Module -> Either Text Module
resolveModule self file importable flat = do
  let (importErrors, imported) = applyImports importable (moduleImports flat)
  fixed <- first (renderSyntaxError file) (fixProgram (exFixities imported) flat)
  let (nameErrors, m) = resolveNames self imported fixed
      -- Syntax can use the prelude's names even where they are hidden: do uses bindEff.
      behindSyntax = Set.fromList [ n | n@(Global _ _) <- Map.elems (exValues importable) ]
      scope = scopeOf imported & #valueNames %~ Set.union behindSyntax
  case importErrors <> nameErrors <> checkModule scope m of
    []   -> pure m
    errs -> Left (renderScopeErrors file (sortOn (\(ScopeError s _) -> spanStart s) errs))

-- | The prelude, and what a program can import: its definitions, and what is
-- built in unless the prelude defines it as well.
loadPrelude :: Either Text (Module, Exports)
loadPrelude = do
  flat <- first (renderSyntaxError preludeFile) (parseFlat preludeFile preludeSource)
  let own = exportsOf preludeModule flat
  m <- resolveModule preludeModule preludeFile (builtinExports `without` own) flat
  pure (m, own `overriding` builtinExports)

preludeFile :: FilePath
preludeFile = "Prelude.prim"

-- | Parse a program to show its syntax. Its names aren't resolved; the prelude
-- only matters for the fixities of its operators.
parseWithPrelude :: FilePath -> Text -> Either Text Module
parseWithPrelude file src = do
  (_, prelude) <- loadPrelude
  first (renderSyntaxError file) $ do
    flat <- parseFlat file src
    fixProgram (exFixities (snd (applyImports prelude (moduleImports flat)))) flat

-- | Parse and check a program, with the prelude in scope. Errors come back
-- rendered, in the order the checks run.
checkProgram :: FilePath -> Text -> Either Text Checked
checkProgram file src = do
  (Module _ preDs, prelude) <- loadPrelude
  Module is ds <- first (renderSyntaxError file) (parseFlat file src)
    >>= resolveModule mainModule file prelude
  let m = Module is (preDs <> ds)
  -- The prelude doesn't depend on the program, so if both together have errors, those
  -- it has by itself come first, with its name.
  types <- case checkTypes file m of
    Left errs -> checkTypes preludeFile (Module [] preDs) >> Left errs
    ok        -> ok
  pure Checked { checkedModule = m, checkedPrelude = prelude, checkedTypes = types }

-- | Infer the types of a resolved module and check that its matches are
-- exhaustive.
checkTypes :: FilePath -> Module -> Either Text (Map Name Scheme)
checkTypes file m = do
  types <- first (renderTypeErrors file) (typeCheck m)
  case checkExhaustive (Global preludeModule "otherwise") m of
    []   -> pure types
    errs -> Left (renderExhaustiveErrors file errs)

-- | The types of the definitions of the program itself, by name.
checkedDefinitions :: Checked -> [(Text, Scheme)]
checkedDefinitions c = [ (n, t) | (Global m n, t) <- Map.toList (checkedTypes c), m == mainModule ]

-- | Compile a module of definitions, whatever the type of its @main@.
compileModule :: FilePath -> Text -> Either Text ByteString
compileModule file src = checkProgram file src >>= generate

-- | Compile a program for the host to run. Its @main@, and its @resume@ if
-- it has one (where it takes over from an earlier version of itself), must
-- have the types the host relies on.
compileProgram :: FilePath -> Text -> Either Text ByteString
compileProgram file src = do
  c <- checkProgram file src
  when (isNothing (typeOfMine c "main")) . Left $
    file' <> ": a program needs a definition of 'main : " <> mainType <> "'"
  for_ [ ("main", mainType), ("resume", "Resolver -> Wire -> Eff r ()") ] $ \(name, ty) ->
    for_ (typeOfMine c name) $ \actual ->
      unless (hasType c name ty) . Left $
        file' <> ": '" <> name <> "' must have the type " <> ty
          <> ", but it is " <> renderScheme actual
  generate c
  where
    file'    = cs file
    mainType = "Resolver -> Eff r ()"

typeOfMine :: Checked -> Text -> Maybe Scheme
typeOfMine c name = Map.lookup (Global mainModule name) (checkedTypes c)

-- | Whether a definition of the program can be used at a type, for some choice of
-- the type's variables: checked by adding a definition that does so, in a module of
-- its own, where the type means what it does in the prelude.
hasType :: Checked -> Text -> Text -> Bool
hasType c name ty = isRight $ do
  flat <- first (renderSyntaxError "") . parseFlat "" $
    "probe =\n  let\n    accept : (" <> ty <> ") -> ()\n    accept _ = ()\n  in accept " <> name
  let prelude = checkedPrelude c
      visible = prelude { exValues = Map.insert (Name name) (Global mainModule name) (exValues prelude) }
  Module _ probe <- resolveModule "Probe" "" visible flat
  first (renderTypeErrors "") (typeCheck (Module [] (moduleDecls (checkedModule c) <> probe)))

-- | Generate code, exporting the host's entry points.
generate :: Checked -> Either Text ByteString
generate c = do
  prog <- desugarModule special (checkedModule c)
  lowerProgram [ (n, globalText (Global mainModule n)) | n <- [ "main", "resume" ] ] prog
  where
    special = Set.fromList (map (Global preludeModule) [ "&&", "||", "otherwise" ])
