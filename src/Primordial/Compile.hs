{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}
{-# LANGUAGE TupleSections     #-}

-- | The whole pipeline from source text to checked syntax and to a WASM
-- module: parse, resolve names and check the scope, for the modules that come with the
-- compiler and each module of the program separately; then, for all together, type check,
-- exhaustiveness check and code generation. "Primordial.Join" makes the text of a
-- program that has several files.
--
-- Some modules come with the compiler: the prelude, which is part of every program, and the
-- 'libraries', which are part of those that import them. None of them is in the program's text.
module Primordial.Compile
  ( Access(..)
  , Checked(..)
  , Old
  , Provided(..)
  , Resolved(..)
  , checkProgram
  , checkProgramSince
  , checkedDefinitions
  , compileModule
  , compileModuleSince
  , compileModuleWith
  , compileProgram
  , compileProgramSince
  , compileProgramWith
  , desugared
  , parseOld
  , parseWithPrelude
  , providedSources
  , resolveProgram
  ) where

import Primordial.Prelude hiding ( TypeError )

import Data.FileEmbed ( embedFile )

import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict    as Map
import qualified Data.Set           as Set

import Primordial.Codegen.Desugar ( Program
                                  , desugarModule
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
                                  , oneFile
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
import Primordial.Typecheck       ( Old
                                  , Scheme
                                  , checkExhaustive
                                  , checkNewConstructors
                                  , oldVersion
                                  , renderExhaustiveErrors
                                  , renderScheme
                                  , renderTypeErrors
                                  , typeCheck
                                  , typeCheckModule
                                  )

-- | What a program can use of the prelude: what it exports, or everything it defines. The
-- latter is for testing the prelude and the host, for example with requests that no
-- program can make. Nothing outside of the tests should offer it.
data Access = Exported | Everything
  deriving (Eq, Show)

preludeSource :: Text
preludeSource = provided $(embedFile "prelude/Prelude.prim")

-- | The other modules that come with the compiler, each with what it can use of the prelude.
-- They can import those before them. ('compilerModules' has the same names.)
libraries :: [(Text, Access, Text)]
libraries =
  [ ("Bytes", Everything, provided $(embedFile "prelude/Bytes.prim"))
  , (handlersModule, Everything, provided $(embedFile "prelude/Handlers.prim"))
  , ("List", Exported, provided $(embedFile "prelude/List.prim"))
  , ("Map", Exported, provided $(embedFile "prelude/Map.prim"))
  , ("Set", Exported, provided $(embedFile "prelude/Set.prim"))
  ]

-- | The names and sources of all modules that come with the compiler, the prelude first.
providedSources :: [(Text, Text)]
providedSources = (preludeModule, preludeSource) : [ (n, src) | (n, _, src) <- libraries ]

provided :: ByteString -> Text
provided = either (panic . show) identity . decodeUtf8'

-- | A program that passed every check.
data Checked = Checked
  { checkedModule  :: Module
    -- ^ the definitions of all modules together, with the prelude, and with what depends on
    -- types made explicit
  , checkedSource  :: Module               -- ^ the same as it was written, which can be type checked
  , checkedMain    :: Text                 -- ^ the name of the first module, which is the program itself
  , checkedPrelude :: Exports              -- ^ what every module can use
  , checkedTypes   :: Map Name Scheme
  }

-- | Fix the operators of a parsed module and resolve its names, given what is in scope
-- besides its own definitions.
resolveModule :: InScope -> Module -> Either SyntaxError ([ScopeError], Module)
resolveModule others flat = resolveNames others <$> fixProgram (inFixities others) flat

-- | A module that comes with the compiler: its definitions, and what it exports.
data Provided = Provided
  { providedFile    :: Files
  , providedDecls   :: [Decl]
  , providedExports :: Exports
  }

-- | Load a module that comes with the compiler, given what is in scope in it because of its
-- imports. Also gives everything that it defines.
loadModule :: Files -> Text -> ([Import] -> ([ScopeError], InScope)) -> Either Text (Provided, Exports)
loadModule file src scopeFor = do
  flat <- first (renderSyntaxError file) (parseFlat (rootFile file) src)
  let (importErrors, scope)   = scopeFor (moduleImports flat)
      (exportErrors, exports) = exportsOf flat
  (errs, m) <- first (renderSyntaxError file) (resolveModule scope flat)
  case importErrors <> exportErrors <> errs <> checkModule (scopeOf scope) m of
    []    -> pure (Provided file (moduleDecls m) exports, definitionsOf flat)
    wrong -> Left (renderScopeErrors file wrong)

-- | The prelude, which exports what is built in as well, and all that can be used where
-- nothing of it is private.
loadPrelude :: Access -> Either Text (Provided, Exports)
loadPrelude = \case
  Exported   -> exportedPrelude
  Everything -> preludeFor Everything

-- | Loaded only once, however many programs are compiled.
exportedPrelude :: Either Text (Provided, Exports)
exportedPrelude = preludeFor Exported
{-# NOINLINE exportedPrelude #-}

preludeFor :: Access -> Either Text (Provided, Exports)
preludeFor access = do
  (prelude, definitions) <- loadModule "Prelude.prim" preludeSource (const ([], openly builtinExports))
  let everything = definitions `overriding` builtinExports
      exports    = case access of
        Exported   -> providedExports prelude `overriding` builtinExports
        Everything -> everything
  pure (prelude { providedExports = withoutPrims exports }, everything)

-- | The libraries that these imports need, in order, given what the prelude exports and all that
-- it defines.
loadLibraries :: Exports -> Exports -> [Import] -> Either Text [(Text, Provided)]
loadLibraries exported everything wanted = do
  needed <- foldrM need (Set.fromList (names wanted), []) libraries
  reverse <$> foldlM load [] (snd needed)
  where
    names is = [ n | Import _ n _ _ <- is ]

    -- From the last to the first, because they only import those before them.
    need lib@(n, _, src) (seen, found)
      | n `Set.notMember` seen = pure (seen, found)
      | otherwise = do
          flat <- first (renderSyntaxError (fileOf n)) (parseFlat (rootFile (fileOf n)) src)
          pure (Set.union seen (Set.fromList (names (moduleImports flat))), lib : found)

    load loaded (n, access, src) = do
      let prelude = case access of
            Exported   -> exported
            Everything -> everything
      (lib, _) <- loadModule (fileOf n) src (imported prelude (Map.fromList (second providedExports <$> loaded)))
      pure ((n, lib) : loaded)

    fileOf :: Text -> Files
    fileOf n = oneFile (cs n <> ".prim")

-- | A program that has been parsed, before its names are resolved.
data Parsed = Parsed
  { parsedPrelude   :: Provided
  , parsedLibraries :: [Provided]                    -- ^ those that the program needs
  , parsedErrors    :: [ScopeError]                  -- ^ in what its modules import and export
  , parsedModules   :: NonEmpty (Module, InScope)    -- ^ with what is in scope in each
  }

-- | Parse the text of a program, and load what it uses of what comes with the compiler.
parseModules :: Access -> Files -> Text -> Either Text Parsed
parseModules access files src = do
  (prelude, everything) <- loadPrelude access
  ms <- first (renderSyntaxError files) (parseFlatModules (rootFile files) src)
  libs <- loadLibraries (providedExports prelude) everything (foldMap moduleImports ms)
  let own      = Map.fromList [ (nameOfModule m, exportsOf m) | m <- toList ms ]
      exports  = Map.union (Map.fromList (second providedExports <$> libs)) (snd <$> own)
      scoped m = (,) m <$> imported (providedExports prelude) exports (moduleImports m)
      (importErrors, inScope) = traverse scoped ms
  pure Parsed
    { parsedPrelude   = prelude
    , parsedLibraries = map snd libs
    , parsedErrors    = foldMap fst own <> importCycles (toList ms) <> misnamed Set.empty (toList ms) <> importErrors
    , parsedModules   = inScope
    }
  where
    misnamed seen = \case
      [] -> []
      m : rest ->
        [ ScopeError s ("there is already a module '" <> n <> "'" <> comesWith n)
        | Just (Header s n _) <- [moduleHeader m]
        , n `Set.member` seen || n `elem` compilerModules
        ] <> misnamed (Set.insert (nameOfModule m) seen) rest
    comesWith n = if n `elem` compilerModules then ", which comes with the compiler" else ""

-- | Parse a program to show its syntax. Its names aren't resolved; what its modules
-- import only matters for the fixities of its operators.
parseWithPrelude :: Files -> Text -> Either Text (NonEmpty Module)
parseWithPrelude files src = do
  parsed <- parseModules Exported files src
  first (renderSyntaxError files) $
    traverse (\(m, scope) -> fixProgram (inFixities scope) m) (parsedModules parsed)

-- | A program whose names are resolved and whose scope is checked, before its types are.
data Resolved = Resolved
  { resolvedProvided :: NonEmpty Provided
    -- ^ the prelude and the libraries that the program needs; these are checked
  , resolvedErrors   :: [ScopeError]                 -- ^ in the order of the source
  , resolvedModules  :: NonEmpty Module
  }

resolveProgram :: Access -> Files -> Text -> Either Text Resolved
resolveProgram access files src = do
  parsed <- parseModules access files src
  (errs, ms) <- first (renderSyntaxError files) $
    sequenceA <$> traverse (\(m, scope) -> map (, scope) <$> resolveModule scope m) (parsedModules parsed)
  pure Resolved
    { resolvedProvided = parsedPrelude parsed :| parsedLibraries parsed
    , resolvedErrors   = inOrder (parsedErrors parsed <> errs <> foldMap (\(m, scope) -> checkModule (scopeOf scope) m) ms)
    , resolvedModules  = map fst ms
    }
  where
    inOrder = sortOn (spanStart . errorSpan)

-- | Parse and check a program, with the prelude in scope. Errors come back
-- rendered, in the order the checks run.
checkProgram :: Files -> Text -> Either Text Checked
checkProgram = checkProgramWith Exported

-- | The version of a program that another is made from, for comparing them. It only has to
-- parse.
parseOld :: Files -> Text -> Either Text Old
parseOld files src =
  bimap (renderSyntaxError files) (oldVersion . toList) (parseFlatModules (rootFile files) src)

-- | Also compare the program with the version that it was made from, if there is one.
checkProgramSince :: Maybe Old -> Files -> Text -> Either Text Checked
checkProgramSince old files src = do
  c <- checkProgram files src
  case foldMap (`checkNewConstructors` checkedSource c) old of
    []   -> pure c
    errs -> Left (renderExhaustiveErrors files errs)

checkProgramWith :: Access -> Files -> Text -> Either Text Checked
checkProgramWith access files src = do
  resolved <- resolveProgram access files src
  case resolvedErrors resolved of
    []   -> pass
    errs -> Left (renderScopeErrors files errs)
  let ms        = resolvedModules resolved
      provideds = toList (resolvedProvided resolved)
      m         = Module Nothing [] (foldMap providedDecls provideds <> foldMap moduleDecls ms)
  -- What comes with the compiler doesn't depend on the program, so if all together has
  -- errors, those it has by itself come first, with its name.
  (types, elaborated) <- case checkTypes files m of
    Left errs -> do
      for_ (zip provideds (drop 1 (inits provideds))) $ \(p, upTo) ->
        checkTypes (providedFile p) (Module Nothing [] (foldMap providedDecls upTo))
      Left errs
    ok        -> ok
  pure Checked
    { checkedModule  = elaborated
    , checkedSource  = m
    , checkedMain    = nameOfModule (NE.head ms)
    , checkedPrelude = providedExports (NE.head (resolvedProvided resolved))
    , checkedTypes   = types
    }

-- | Infer the types of resolved definitions and check that their matches are
-- exhaustive.
checkTypes :: Files -> Module -> Either Text (Map Name Scheme, Module)
checkTypes files m = do
  (types, elaborated) <- first (renderTypeErrors files) (typeCheckModule m)
  case checkExhaustive (Global preludeModule "otherwise") elaborated of
    []   -> pure (types, elaborated)
    errs -> Left (renderExhaustiveErrors files errs)

-- | The types of the definitions of the program itself, not of the modules it
-- imports, by name.
checkedDefinitions :: Checked -> [(Text, Scheme)]
checkedDefinitions c = [ (n, t) | (Global m n, t) <- Map.toList (checkedTypes c), m == checkedMain c ]

-- | Compile a module of definitions, whatever the type of its @main@.
compileModule :: Files -> Text -> Either Text ByteString
compileModule = compileModuleWith Exported

compileModuleSince :: Maybe Old -> Files -> Text -> Either Text ByteString
compileModuleSince old files src = checkProgramSince old files src >>= generate

compileModuleWith :: Access -> Files -> Text -> Either Text ByteString
compileModuleWith access files src = checkProgramWith access files src >>= generate

-- | Compile a program for the host to run. Its @main@, and its @resume@ if
-- it has one (where it takes over from an earlier version of itself), must
-- have the types the host relies on.
compileProgram :: Files -> Text -> Either Text ByteString
compileProgram = compileProgramWith Exported

compileProgramWith :: Access -> Files -> Text -> Either Text ByteString
compileProgramWith access files src = checkProgramWith access files src >>= compileChecked files

compileProgramSince :: Maybe Old -> Files -> Text -> Either Text ByteString
compileProgramSince old files src = checkProgramSince old files src >>= compileChecked files

compileChecked :: Files -> Checked -> Either Text ByteString
compileChecked files c = do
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
    Module Nothing [] (moduleDecls (checkedSource c) <> moduleDecls probe)

-- | Generate code, exporting the host's entry points.
generate :: Checked -> Either Text ByteString
generate c = do
  prog <- desugared (checkedModule c)
  lowerProgram [ (n, globalText (Global (checkedMain c) n)) | n <- [ "main", "resume" ] ] prog

-- | A checked module in the language that code is generated from.
desugared :: Module -> Either Text Program
desugared = desugarModule special
  where
    special = Set.fromList (map (Global preludeModule) [ "&&", "||", "otherwise" ])
