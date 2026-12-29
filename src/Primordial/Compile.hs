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
-- Two modules come with the compiler: the prelude, which is part of every program, and
-- @Handlers@, which is part of those that import it. Neither is in the program's text.
module Primordial.Compile
  ( Access(..)
  , Checked(..)
  , Old
  , checkProgram
  , checkProgramSince
  , checkedDefinitions
  , compileModule
  , compileModuleSince
  , compileModuleWith
  , compileProgram
  , compileProgramSince
  , compileProgramWith
  , parseOld
  , parseWithPrelude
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

preludeSource, handlersSource :: Text
preludeSource  = provided $(embedFile "prelude/Prelude.prim")
handlersSource = provided $(embedFile "prelude/Handlers.prim")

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

-- | Fix the operators of a parsed module, resolve its names and check its scope,
-- given what is in scope besides its own definitions.
resolveModule :: InScope -> Module -> Either SyntaxError ([ScopeError], Module)
resolveModule others flat = do
  fixed <- fixProgram (inFixities others) flat
  let (errs, m) = resolveNames others fixed
  pure (errs <> checkModule (scopeOf others) m, m)

-- | A module that comes with the compiler: its definitions, and what it exports.
data Provided = Provided
  { providedDecls   :: [Decl]
  , providedExports :: Exports
  }

-- | Load a module that comes with the compiler, given what is in scope in it. Also gives
-- everything that it defines.
loadModule :: Files -> Text -> InScope -> Either Text (Provided, Exports)
loadModule file src scope = do
  flat <- first (renderSyntaxError file) (parseFlat (rootFile file) src)
  (errs, m) <- first (renderSyntaxError file) (resolveModule scope flat)
  let (exportErrors, exports) = exportsOf flat
  case exportErrors <> errs of
    []    -> pure (Provided (moduleDecls m) exports, definitionsOf flat)
    wrong -> Left (renderScopeErrors file wrong)

-- | The prelude, which exports what is built in as well, and all that can be used where
-- nothing of it is private.
loadPrelude :: Access -> Either Text (Provided, Exports)
loadPrelude access = do
  (prelude, definitions) <- loadModule preludeFile preludeSource (openly builtinExports)
  let everything = definitions `overriding` builtinExports
      exports    = case access of
        Exported   -> providedExports prelude `overriding` builtinExports
        Everything -> everything
  pure (prelude { providedExports = withoutPrims exports }, everything)

-- | The module @Handlers@, given all that the prelude defines, which it can use.
loadHandlers :: Exports -> Either Text Provided
loadHandlers everything = fst <$> loadModule handlersFile handlersSource (onlyPrelude everything)

preludeFile, handlersFile :: Files
preludeFile  = "Prelude.prim"
handlersFile = "Handlers.prim"

-- | A program that has been parsed, before its names are resolved.
data Parsed = Parsed
  { parsedPrelude  :: Provided
  , parsedHandlers :: Maybe Provided                 -- ^ if the program imports it
  , parsedErrors   :: [ScopeError]                   -- ^ in what its modules import and export
  , parsedModules  :: NonEmpty (Module, InScope)     -- ^ with what is in scope in each
  }

-- | Parse the text of a program, and load what it uses of what comes with the compiler.
parseModules :: Access -> Files -> Text -> Either Text Parsed
parseModules access files src = do
  (prelude, everything) <- loadPrelude access
  ms <- first (renderSyntaxError files) (parseFlatModules (rootFile files) src)
  let handled = or [ n == handlersModule | m <- toList ms, Import _ n _ _ <- moduleImports m ]
  handlers <- if handled then Just <$> loadHandlers everything else pure Nothing
  let own      = Map.fromList [ (nameOfModule m, exportsOf m) | m <- toList ms ]
      exports  = maybe identity (Map.insert handlersModule . providedExports) handlers (snd <$> own)
      scoped m = (,) m <$> imported (providedExports prelude) exports (moduleImports m)
      (importErrors, inScope) = traverse scoped ms
  pure Parsed
    { parsedPrelude  = prelude
    , parsedHandlers = handlers
    , parsedErrors   = foldMap fst own <> importCycles (toList ms) <> misnamed Set.empty (toList ms) <> importErrors
    , parsedModules  = inScope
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
  parsed <- parseModules access files src
  (scopeErrors, ms) <- first (renderSyntaxError files) $
    sequenceA <$> traverse (\(m, scope) -> resolveModule scope m) (parsedModules parsed)
  case parsedErrors parsed <> scopeErrors of
    []   -> pass
    errs -> Left (renderScopeErrors files (sortOn (spanStart . errorSpan) errs))
  let preDs     = providedDecls (parsedPrelude parsed)
      handlerDs = foldMap providedDecls (parsedHandlers parsed)
      m         = Module Nothing [] (preDs <> handlerDs <> foldMap moduleDecls ms)
  -- What comes with the compiler doesn't depend on the program, so if all together has
  -- errors, those it has by itself come first, with its name.
  (types, elaborated) <- case checkTypes files m of
    Left errs -> do
      void (checkTypes preludeFile (Module Nothing [] preDs))
      void (checkTypes handlersFile (Module Nothing [] (preDs <> handlerDs)))
      Left errs
    ok        -> ok
  pure Checked
    { checkedModule  = elaborated
    , checkedSource  = m
    , checkedMain    = nameOfModule (NE.head ms)
    , checkedPrelude = providedExports (parsedPrelude parsed)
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
  prog <- desugarModule special (checkedModule c)
  lowerProgram [ (n, globalText (Global (checkedMain c) n)) | n <- [ "main", "resume" ] ] prog
  where
    special = Set.fromList (map (Global preludeModule) [ "&&", "||", "otherwise" ])
