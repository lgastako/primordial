{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Free variables and dependency analysis over fixity-resolved syntax.
--
-- The type checker needs to infer the bindings of a block (a module, or a
-- @let@ or @where@) in dependency order, generalising each group of mutually
-- recursive bindings together. 'bindingGroups' computes those groups. Free
-- variables are also what a definition store will need to find the
-- definitions a definition refers to.
--
-- Everything here assumes the input has been through fixity resolution (no
-- @*OpSeq@ nodes) and, for the results to be meaningful, the scope check in
-- "Primordial.Syntax.Scope".
module Primordial.Syntax.Deps
  ( BindGroup(..)
  , bindingGroups
  , components
  , declBinders
  , declFreeVars
  , freeVars
  , patBinders
  , signatures
  , typeCons
  ) where

import Primordial.Prelude

import Data.Graph ( SCC( AcyclicSCC )
                  , flattenSCC
                  , stronglyConnComp
                  )

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set

import Primordial.Syntax.AST

-- | A set of bindings to infer together.
data BindGroup = BindGroup
  { decls     :: [Decl]  -- ^ the equations ('DFun's) of the group
  , recursive :: Bool    -- ^ whether the group refers to itself
  } deriving (Eq, Generic, Show)

-- | Split the bindings of a block into groups, each depending only on groups
-- before it (Haskell 2010, section 4.5.1).
--
-- A reference to a binding that has a type signature does not count as a
-- dependency: such a binding can be used at its declared type before it has
-- been inferred, so it doesn't tie bindings together. (It follows that a
-- self-recursive binding with a signature is a non-recursive group.)
--
-- Assumes each name is bound once; the scope check rejects duplicates.
bindingGroups :: [Decl] -> [BindGroup]
bindingGroups ds = [ BindGroup grp isCyclic | (grp, isCyclic) <- components nodes ]
  where
    bound  = Set.fromList (map snd (declBinders ds))
    signed = Set.fromList [ n | DSig _ ns _ <- ds, n <- ns ]
    nodes  =
      [ (d, n, Set.toList (declFreeVars d `Set.intersection` bound `Set.difference` signed))
      | d@(DFun _ n _) <- ds
      ]

-- | The strongly connected components of a dependency graph, each after the
-- ones it depends on, with whether it is cyclic: has more than one node, or
-- a node that depends on itself.
components :: Ord k => [(a, k, [k])] -> [([a], Bool)]
components = map component . stronglyConnComp
  where
    component c = (flattenSCC c, isCyclic c)
    isCyclic = \case
      AcyclicSCC _ -> False
      _            -> True

-- | The type signatures of a block.
signatures :: [Decl] -> Map Name Type
signatures ds = Map.fromList [ (n, t) | DSig _ ns t <- ds, n <- ns ]

-- * Binders

-- | The names a block of declarations binds, in order.
declBinders :: [Decl] -> [(Span, Name)]
declBinders ds = [ (s, n) | DFun s n _ <- ds ]

-- | The variables a pattern binds, left to right.
patBinders :: Pat -> [(Span, Name)]
patBinders = \case
  PVar s n       -> [(s, n)]
  PWild _        -> []
  PAs s n p      -> (s, n) : patBinders p
  PLit _ _       -> []
  PCon _ _ ps    -> concatMap patBinders ps
  PRecord _ _ fs -> concat [ patBinders p | Field _ _ p <- fs ]
  PTuple _ ps    -> concatMap patBinders ps
  PList _ ps     -> concatMap patBinders ps
  POpSeq _ _     -> unresolved "pattern operator sequence"

-- * Types

-- | The type constructors in a type, those of effects included.
typeCons :: Type -> [Name]
typeCons = \case
  TVar _ _    -> []
  TCon _ n    -> [n]
  TApp _ f x  -> typeCons f <> typeCons x
  TFun _ a b  -> typeCons a <> typeCons b
  TTuple _ ts -> concatMap typeCons ts
  TList _ t   -> typeCons t
  TRow _ ls _ -> concatMap typeCons ls
  TQual _ _ t -> typeCons t

-- * Free variables

-- | The free value variables of an expression, operators included. Constructors
-- are not variables.
freeVars :: Expr -> Set Name
freeVars = \case
  EVar _ n       -> Set.singleton n
  ECon _ _       -> mempty
  ELit _ _       -> mempty
  EApp _ f x     -> freeVars f <> freeVars x
  ERecord _ _ fs -> foldMap (foldMap freeVars) fs
  EField _ e _ _ -> freeVars e
  EUpdate _ e fs _ -> freeVars e <> foldMap (foldMap freeVars) fs
  ELam _ ps b    -> freeVars b `Set.difference` bindersOf ps
  ELet _ ds b    -> (foldMap declFreeVars ds <> freeVars b) `Set.difference` declNames ds
  EIf _ c t e    -> freeVars c <> freeVars t <> freeVars e
  ELamCase _ as  -> foldMap altFreeVars as
  ECase _ e as   -> freeVars e <> foldMap altFreeVars as
  EDo _ ss       -> stmtsFreeVars ss
  ETuple _ es    -> foldMap freeVars es
  EList _ es     -> foldMap freeVars es
  EAnn _ e _     -> freeVars e
  ENeg _ e       -> freeVars e
  EOp _ n l r    -> operator n <> freeVars l <> freeVars r
  EOpSeq _ _     -> unresolved "operator sequence"
  where
    operator n
      | isConName n = mempty
      | otherwise   = Set.singleton n
    stmtsFreeVars = \case
      []                 -> mempty
      SExpr _ e : rest   -> freeVars e <> stmtsFreeVars rest
      SBind _ p e : rest -> freeVars e <> (stmtsFreeVars rest `Set.difference` bindersOf [p])
      SLet _ ds : rest   -> (foldMap declFreeVars ds <> stmtsFreeVars rest) `Set.difference` declNames ds
    altFreeVars (CaseAlt _ p r) = rhsFreeVars r `Set.difference` bindersOf [p]

-- | The free variables of a declaration: for a function, its own name too
-- if it is recursive.
declFreeVars :: Decl -> Set Name
declFreeVars = \case
  DFun _ _ clauses -> foldMap clauseFreeVars clauses
  _                -> mempty
  where
    clauseFreeVars (Clause _ ps r) = rhsFreeVars r `Set.difference` bindersOf ps

-- | @where@ bindings scope over every guard and body.
rhsFreeVars :: Rhs -> Set Name
rhsFreeVars (Rhs _ body ws) =
  (bodyVars <> foldMap declFreeVars ws) `Set.difference` declNames ws
  where
    bodyVars = case body of
      Unguarded e -> freeVars e
      Guarded gs  -> foldMap (\(Guard _ c e) -> freeVars c <> freeVars e) gs

bindersOf :: [Pat] -> Set Name
bindersOf = Set.fromList . map snd . concatMap patBinders

declNames :: [Decl] -> Set Name
declNames = Set.fromList . map snd . declBinders

unresolved :: Text -> a
unresolved what =
  panic ("Primordial.Syntax.Deps: unresolved " <> what <> " (fixity resolution must run first)")
