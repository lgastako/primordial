{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Name resolution: which definition each name of a module stands for.
--
-- A module's own top-level definitions and those it imports become 'Global'
-- names, which say what module they come from, so definitions with the same
-- name in different modules can't be confused by anything after this pass.
-- These stay a plain 'Name':
--
-- * local variables and type variables, which shadow everything else;
-- * what is built in ("Primordial.Syntax.Builtins");
-- * names that aren't in scope. The scope check reports them, given the scope
--   of what was imported ('scopeOf').
--
-- A name that a module both defines and imports is ambiguous, which is an
-- error where it is used. The module can hide the imported one.
module Primordial.Syntax.Resolve
  ( Exports(..)
  , applyImports
  , builtinExports
  , exportsOf
  , overriding
  , resolveNames
  , scopeOf
  , without
  ) where

import Primordial.Prelude

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set

import Primordial.Syntax.AST
import Primordial.Syntax.Deps   ( declBinders
                                , patBinders
                                )
import Primordial.Syntax.Fixity ( FixityEnv
                                , defaultFixities
                                )
import Primordial.Syntax.Scope  ( Scope(..)
                                , ScopeError( ScopeError )
                                , builtinScope
                                )

-- | What a module offers to others, by the names it is written with.
data Exports = Exports
  { exValues   :: Map Name Name
  , exCons     :: Map Name (Name, Int)    -- ^ with the number of fields
  , exTypes    :: Map Name (Name, [Name]) -- ^ with the constructors
  , exFixities :: FixityEnv
  } deriving (Eq, Show)

builtinExports :: Exports
builtinExports = Exports
  { exValues   = Map.fromSet identity (valueNames builtinScope)
  , exCons     = Map.mapWithKey (,) (conArities builtinScope)
  , exTypes    = Map.fromSet (\n -> (n, [ c | n == Name "Bool", c <- [Name "False", Name "True"] ]))
                   (typeNames builtinScope)
  , exFixities = defaultFixities
  }

-- | Everything a module defines at top level.
exportsOf :: Text -> Module -> Exports
exportsOf self (Module _ ds) = Exports
  { exValues   = Map.fromList [ (n, global n) | DFun _ n _ <- ds ]
  , exCons     = Map.fromList
      [ (c, (global c, length ts)) | DData _ _ _ cons <- ds, ConDecl _ c ts <- cons ]
  , exTypes    = Map.fromList $
      [ (n, (global n, [ c | ConDecl _ c _ <- cons ])) | DData _ n _ cons <- ds ]
      <> [ (n, (global n, [])) | DType _ n _ _ <- ds ]
  , exFixities = Map.fromList [ (n, f) | DFixity _ f ns <- ds, n <- ns ]
  }
  where
    global = Global self . unName

-- | The first exports, and those of the second with other names.
overriding :: Exports -> Exports -> Exports
overriding a b = Exports
  { exValues   = Map.union (exValues a) (exValues b')
  , exCons     = Map.union (exCons a) (exCons b')
  , exTypes    = Map.union (exTypes a) (exTypes b')
  , exFixities = Map.union (exFixities a) (exFixities b')
  }
  where
    b' = b `without` a

-- | The first exports, except for names that the second have too.
without :: Exports -> Exports -> Exports
without b a = Exports
  { exValues   = exValues b `Map.difference` exValues a
  , exCons     = exCons b `Map.difference` exCons a
  , exTypes    = exTypes b `Map.difference` exTypes a
  , exFixities = exFixities b `Map.difference` exValues a `Map.difference` exCons a
  }

-- | The scope that imports give a module.
scopeOf :: Exports -> Scope
scopeOf ex = Scope
  { valueNames = Set.fromList (Map.elems (exValues ex))
  , conArities = Map.fromList (Map.elems (exCons ex))
  , typeNames  = Set.fromList (map fst (Map.elems (exTypes ex)))
  }

-- | What is left of the prelude's exports after a module's imports. The
-- prelude is always imported; an import can only hide some of it.
applyImports :: Exports -> [Import] -> ([ScopeError], Exports)
applyImports prelude = foldl' apply ([], prelude)
  where
    apply (errs, ex) (Import s n items)
      | n /= Name preludeModule =
          (errs <> [ScopeError s ("there is no module '" <> unName n <> "'")], ex)
      | otherwise = (errs <> concatMap missing items, foldl' hide ex items)
    known n = Map.member n (exValues prelude) || Map.member n (exCons prelude)
      || Map.member n (exTypes prelude)
    missing (ImportItem s n _) =
      [ ScopeError s ("the prelude has no '" <> unName n <> "' to hide") | not (known n) ]
    hide ex (ImportItem _ n withCons) =
      let cons = if withCons then foldMap snd (Map.lookup n (exTypes prelude)) else []
          gone = Set.fromList (n : cons)
      in Exports
        { exValues   = exValues ex `Map.withoutKeys` gone
        , exCons     = exCons ex `Map.withoutKeys` gone
        , exTypes    = Map.delete n (exTypes ex)
        , exFixities = exFixities ex `Map.withoutKeys` gone
        }

-- * The pass

-- | A result, and the errors on the way to it.
type Resolved a = ([ScopeError], a)

-- | Resolve the names of a module (after fixity resolution), given what it
-- imports. An ambiguous name is reported where it is first used.
resolveNames :: Text -> Exports -> Module -> Resolved Module
resolveNames self imported m@(Module is ds) = first firstOfEach (Module is <$> traverse top ds)
  where
    own = exportsOf self m

    firstOfEach = Map.elems . Map.fromListWith (\_ e -> e) . map (\e@(ScopeError _ msg) -> (msg, e))
      . sortOn (\(ScopeError s _) -> spanStart s)

    choose :: (Exports -> Map Name Name) -> Span -> Name -> Resolved Name
    choose names s n = case (Map.lookup n (names own), Map.lookup n (names imported)) of
      (Just a, Nothing)  -> pure a
      (Nothing, Just b)  -> pure b
      (Nothing, Nothing) -> pure n
      (Just a, Just _)   -> ([ambiguous s n], a)

    ambiguous s n = ScopeError s $
      "'" <> unName n <> "' is ambiguous: both this program and the prelude define it"
        <> "\n  to use this program's, begin it with: import Prelude hiding (" <> written <> ")"
      where
        written = if isOperatorName n then "(" <> unName n <> ")" else unName n

    value    = choose exValues
    con      = choose (map fst . exCons)
    typeName = choose (map fst . exTypes)

    global :: Name -> Name
    global = Global self . unName

    top :: Decl -> Resolved Decl
    top = \case
      DSig s ns t       -> DSig s (map global ns) <$> type' t
      DFun s n clauses  -> DFun s (global n) <$> traverse (clause Set.empty) clauses
      DData s n vs cons -> DData s (global n) vs <$> traverse conDecl cons
      DType s n vs t    -> DType s (global n) vs <$> type' t
      DFixity s f ns    -> pure (DFixity s f (map global ns))

    conDecl (ConDecl s c ts) = ConDecl s (global c) <$> traverse type' ts

    -- The set holds the local variables in scope.
    local' :: Set Name -> Decl -> Resolved Decl
    local' vars = \case
      DSig s ns t      -> DSig s ns <$> type' t
      DFun s n clauses -> DFun s n <$> traverse (clause vars) clauses
      d                -> pure d

    clause vars (Clause s ps r) = Clause s <$> traverse pat ps <*> rhs (bindPats ps vars) r

    rhs vars (Rhs s body ws) = Rhs s <$> body' <*> traverse (local' vars') ws
      where
        vars' = bindDecls ws vars
        body' = case body of
          Unguarded e -> Unguarded <$> expr vars' e
          Guarded gs  -> Guarded <$> traverse guard' gs
        guard' (Guard gs c e) = Guard gs <$> expr vars' c <*> expr vars' e

    expr :: Set Name -> Expr -> Resolved Expr
    expr vars = \case
      EVar s n     -> EVar s <$> variable s n
      ECon s n     -> ECon s <$> con s n
      e@ELit{}     -> pure e
      EApp s f x   -> EApp s <$> go f <*> go x
      ELam s ps b  -> ELam s <$> traverse pat ps <*> expr (bindPats ps vars) b
      ELet s ds' b -> let vars' = bindDecls ds' vars
                      in ELet s <$> traverse (local' vars') ds' <*> expr vars' b
      EIf s c t e  -> EIf s <$> go c <*> go t <*> go e
      ECase s e as -> ECase s <$> go e <*> traverse alternative as
      ETuple s es  -> ETuple s <$> traverse go es
      EList s es   -> EList s <$> traverse go es
      EAnn s e t   -> EAnn s <$> go e <*> type' t
      ENeg s e     -> ENeg s <$> go e
      EOp s n l r  -> EOp s <$> (if isConName n then con s n else variable s n) <*> go l <*> go r
      e@EOpSeq{}   -> pure e
      where
        go = expr vars
        variable s n
          | n `Set.member` vars = pure n
          | otherwise           = value s n
        alternative (CaseAlt s p r) = CaseAlt s <$> pat p <*> rhs (bindPats [p] vars) r

    pat :: Pat -> Resolved Pat
    pat = \case
      PCon s n ps -> PCon s <$> con s n <*> traverse pat ps
      PTuple s ps -> PTuple s <$> traverse pat ps
      PList s ps  -> PList s <$> traverse pat ps
      p           -> pure p

    type' :: Type -> Resolved Type
    type' = \case
      t@TVar{}    -> pure t
      TCon s n    -> TCon s <$> typeName s n
      TApp s f x  -> TApp s <$> type' f <*> type' x
      TFun s a b  -> TFun s <$> type' a <*> type' b
      TTuple s ts -> TTuple s <$> traverse type' ts
      TList s t   -> TList s <$> type' t
      TRow s ls r -> TRow s <$> traverse type' ls <*> traverse type' r

bindPats :: [Pat] -> Set Name -> Set Name
bindPats ps = Set.union (Set.fromList (map snd (concatMap patBinders ps)))

bindDecls :: [Decl] -> Set Name -> Set Name
bindDecls ds = Set.union (Set.fromList (map snd (declBinders ds)))
