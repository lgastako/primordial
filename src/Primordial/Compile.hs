{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}
{-# LANGUAGE TupleSections     #-}

-- | The whole pipeline from source text to checked syntax and to a WASM
-- module: parse, resolve names and check the scope, for the prelude and each
-- module of the program separately; then, for all together, type check,
-- exhaustiveness check and code generation. "Primordial.Join" makes the text of a
-- program that has several files.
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

import Data.FileEmbed ( embedFile )

import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict    as Map
import qualified Data.Set           as Set

import Primordial.Codegen.Desugar ( desugarModule
                                  , globalText
                                  )
import Primordial.Codegen.Wasm    ( lowerProgram )
import Primordial.Syntax          ( SyntaxError
                                  , fixProgram
                                  , parseFlat
                                  , parseFlatModules
                                  , renderSyntaxError
                                  )
import Primordial.Syntax.AST
import Primordial.Syntax.Files    ( Files
                                  , rootFile
                                  )
import Primordial.Syntax.Resolve  ( Exports(..)
                                  , InScope(..)
                                  , builtinExports
                                  , called
                                  , definitionsOf
                                  , exportsOf
                                  , importCycles
                                  , imported
                                  , onlyPrelude
                                  , openly
                                  , overriding
                                  , resolveNames
                                  , scopeOf
                                  , withoutPrims
                                  )
import Primordial.Syntax.Scope    ( ScopeError( ScopeError )
                                  , checkModule
                                  , errorSpan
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
  { checkedModule  :: Module               -- ^ the definitions of the prelude and of all modules together
  , checkedMain    :: Text                 -- ^ the name of the first module, which is the program itself
  , checkedPrelude :: Exports              -- ^ what every module can use
  , checkedTypes   :: Map Name Scheme
  }

-- | Fix the operators of a parsed module, resolve its names and check its scope,
-- given what is in scope besides its own definitions.
resolveModule :: InScope -> Module -> Either SyntaxError ([ScopeError], Module)
resolveModule others flat = do
  fixed <- fixProgram (inFixities others) flat
  let (errs, m) = resolveNames others fixed
  pure (errs <> checkModule (scopeOf others) m, m)

-- | The prelude's definitions, and what other modules can use of them and of what is
-- built in.
loadPrelude :: Either Text ([Decl], Exports)
loadPrelude = do
  flat <- first (renderSyntaxError preludeFile) (parseFlat (rootFile preludeFile) preludeSource)
  -- The prelude has no header, because it exports everything.
  let named = flat { moduleHeader = Just (Header noSpan preludeModule []) }
  (errs, m) <- first (renderSyntaxError preludeFile) (resolveModule (openly builtinExports) named)
  unless (null errs) $ Left (renderScopeErrors preludeFile errs)
  pure (moduleDecls m, withoutPrims (definitionsOf named `overriding` builtinExports))

preludeFile :: Files
preludeFile = "Prelude.prim"

-- | Parse the text of a program, and find what is in scope in each of its modules,
-- with the errors in what they import and export.
parseModules :: Files -> Text -> Exports -> Either Text ([ScopeError], NonEmpty (Module, InScope))
parseModules files src prelude = do
  ms <- first (renderSyntaxError files) (parseFlatModules (rootFile files) src)
  let exports = Map.fromList [ (nameOfModule m, exportsOf m) | m <- toList ms ]
      scoped m = (,) m <$> imported prelude (snd <$> exports) (moduleImports m)
      errs     = foldMap fst exports <> importCycles (toList ms) <> misnamed Set.empty (toList ms)
  pure (first (errs <>) (traverse scoped ms))
  where
    misnamed seen = \case
      [] -> []
      m : rest ->
        [ ScopeError s ("there is already a module '" <> n <> "'")
        | Just (Header s n _) <- [moduleHeader m]
        , n `Set.member` Set.insert preludeModule seen
        ] <> misnamed (Set.insert (nameOfModule m) seen) rest

-- | Parse a program to show its syntax. Its names aren't resolved; what its modules
-- import only matters for the fixities of its operators.
parseWithPrelude :: Files -> Text -> Either Text (NonEmpty Module)
parseWithPrelude files src = do
  (_, prelude) <- loadPrelude
  (_, ms) <- parseModules files src prelude
  first (renderSyntaxError files) (traverse (\(m, scope) -> fixProgram (inFixities scope) m) ms)

-- | Parse and check a program, with the prelude in scope. Errors come back
-- rendered, in the order the checks run.
checkProgram :: Files -> Text -> Either Text Checked
checkProgram files src = do
  (preDs, prelude) <- loadPrelude
  (importErrors, scoped) <- parseModules files src prelude
  (scopeErrors, ms) <- first (renderSyntaxError files) $
    sequenceA <$> traverse (\(m, scope) -> resolveModule scope m) scoped
  case importErrors <> scopeErrors of
    []   -> pass
    errs -> Left (renderScopeErrors files (sortOn (spanStart . errorSpan) errs))
  let m = Module Nothing [] (preDs <> foldMap moduleDecls ms)
  -- The prelude doesn't depend on the program, so if both together have errors, those
  -- it has by itself come first, with its name.
  types <- case checkTypes files m of
    Left errs -> checkTypes preludeFile (Module Nothing [] preDs) >> Left errs
    ok        -> ok
  pure Checked
    { checkedModule  = m
    , checkedMain    = nameOfModule (NE.head ms)
    , checkedPrelude = prelude
    , checkedTypes   = types
    }

-- | Infer the types of resolved definitions and check that their matches are
-- exhaustive.
checkTypes :: Files -> Module -> Either Text (Map Name Scheme)
checkTypes files m = do
  types <- first (renderTypeErrors files) (typeCheck m)
  case checkExhaustive (Global preludeModule "otherwise") m of
    []   -> pure types
    errs -> Left (renderExhaustiveErrors files errs)

-- | The types of the definitions of the program itself, not of the modules it
-- imports, by name.
checkedDefinitions :: Checked -> [(Text, Scheme)]
checkedDefinitions c = [ (n, t) | (Global m n, t) <- Map.toList (checkedTypes c), m == checkedMain c ]

-- | Compile a module of definitions, whatever the type of its @main@.
compileModule :: Files -> Text -> Either Text ByteString
compileModule files src = checkProgram files src >>= generate

-- | Compile a program for the host to run. Its @main@, and its @resume@ if
-- it has one (where it takes over from an earlier version of itself), must
-- have the types the host relies on.
compileProgram :: Files -> Text -> Either Text ByteString
compileProgram files src = do
  c <- checkProgram files src
  when (isNothing (typeOfMine c "main")) . Left $
    file' <> ": a program needs a definition of 'main : " <> mainType <> "'"
  for_ [ ("main", mainType), ("resume", "Resolver -> Wire -> Eff r ()") ] $ \(name, ty) ->
    for_ (typeOfMine c name) $ \actual ->
      unless (hasType c name ty) . Left $
        file' <> ": '" <> name <> "' must have the type " <> ty
          <> ", but it is " <> renderScheme actual
  generate c
  where
    file'    = cs (rootFile files)
    mainType = "Resolver -> Eff r ()"

typeOfMine :: Checked -> Text -> Maybe Scheme
typeOfMine c name = Map.lookup (Global (checkedMain c) name) (checkedTypes c)

-- | Whether a definition of the program can be used at a type, for some choice of
-- the type's variables: checked by adding a definition that does so, in a module of
-- its own, where the type means what it does in the prelude.
hasType :: Checked -> Text -> Text -> Bool
hasType c name ty = isRight $ do
  flat <- first (renderSyntaxError "") . parseFlat "" $
    "probe =\n  let\n    accept : (" <> ty <> ") -> ()\n    accept _ = ()\n  in accept Program." <> name
  let program = Exports
        { exValues   = Map.singleton (Name name) (Global (checkedMain c) name)
        , exCons     = Map.empty
        , exTypes    = Map.empty
        , exFixities = Map.empty
        }
      noModule = Header noSpan "(probe)" []  -- a name that no module can have
      visible = onlyPrelude (checkedPrelude c) <> called "Program" (checkedMain c) program
  (_, probe) <- first (renderSyntaxError "") (resolveModule visible flat { moduleHeader = Just noModule })
  first (renderTypeErrors "") . typeCheck $
    Module Nothing [] (moduleDecls (checkedModule c) <> moduleDecls probe)

-- | Generate code, exporting the host's entry points.
generate :: Checked -> Either Text ByteString
generate c = do
  prog <- desugarModule special (checkedModule c)
  lowerProgram [ (n, globalText (Global (checkedMain c) n)) | n <- [ "main", "resume" ] ] prog
  where
    special = Set.fromList (map (Global preludeModule) [ "&&", "||", "otherwise" ])
