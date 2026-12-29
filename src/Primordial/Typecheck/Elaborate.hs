{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedLabels  #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the type checker has found out, written into the program, so that no later pass
-- has to know about types.
--
-- * Which record @m.text@ and @m { text = x }@ mean depends on the type of @m@. They are
--   replaced by a @case@ with the record's constructor.
-- * A @do@ block becomes applications of @>>=@, for the monad it turned out to be in.
-- * An instance of a class becomes a value, its dictionary: a constructor with the
--   dictionaries of the superclasses and the methods. A function whose type has constraints
--   gets a parameter for each of them, and whoever uses it passes the dictionaries. A method
--   takes its implementation out of a dictionary, but where the instance is known, its
--   function is called directly.
--
-- "Primordial.Typecheck.Infer" collects the 'Evidence' for this.
module Primordial.Typecheck.Elaborate
  ( Dict(..)
  , DictType(..)
  , Evidence(..)
  , Place
  , Record(..)
  , Use(..)
  , bindName
  , elaborate
  , moduleOf
  , noEvidence
  , superName
  ) where

import Primordial.Prelude

import Control.Lens ( (^.) )

import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict    as Map

import Primordial.Syntax.AST

-- | A constructor and the names of its fields, in order.
data Record = Record Name [Name]
  deriving (Eq, Show)

-- | Where something is: the module of the definition, because positions in different
-- modules can be the same, and the span.
type Place = (Text, Span)

-- | Where the dictionary for a constraint comes from.
data Dict
  = DictRef Int          -- ^ what was found for the constraint with this number
  | DictParam Name       -- ^ a parameter of the definition around it
  | DictInst Name [Dict] -- ^ an instance, given those for its context
  | DictSuper Name Dict  -- ^ a superclass, by what takes it out of the dictionary ('superName')
  deriving (Eq, Show)

-- | The dictionaries to pass where a definition is used.
data Use
  = UseDicts [Dict]
  | UseGroup Int  -- ^ within its own group of bindings: the parameters of that
  deriving (Eq, Show)

-- | A class: its superclasses and methods, in the order that they have in dictionaries.
data DictType = DictType Name [Name] [Name]
  deriving (Eq, Show)

data Evidence = Evidence
  { records   :: Map Place Record    -- ^ which one an access or update is about
  , uses      :: Map Place Use       -- ^ of names with constraints
  , abstracts :: Map Place [Name]    -- ^ the parameters for dictionaries of a definition or annotation
  , groups    :: IntMap [Name]       -- ^ and of all the definitions in a group
  , found     :: IntMap Dict         -- ^ see 'DictRef'
  , dictTypes :: [DictType]
  , instances :: [(Name, [Name], Name, [Dict], [Name])]
    -- ^ a name, parameters, class, dictionaries of superclasses and functions for the methods
  , methods   :: Map (Name, Name) Name  -- ^ the function for a method in an instance
  , functions :: [Decl]              -- ^ those functions, and the defaults
  } deriving (Eq, Generic, Show)

noEvidence :: Evidence
noEvidence = Evidence Map.empty Map.empty Map.empty IntMap.empty IntMap.empty [] [] Map.empty []

-- | What sequences the statements of a @do@ block, whatever the program calls so.
bindName :: Name
bindName = Global preludeModule ">>="

-- | The constructor of a class's dictionaries. No program can write such a name.
dictName :: Name -> Name
dictName c = Global (moduleOf c) ("dictionary of " <> unName c)

-- | The function that takes a superclass's dictionary out of a class's.
superName :: Name -> Name -> Name
superName c s = Global (moduleOf c) (moduleOf s <> "." <> unName s <> " of " <> unName c)

elaborate :: Evidence -> Module -> Module
elaborate ev (Module header is ds) = Module header is . concat $
  [ [ top d | d <- ds <> ev ^. #functions, not (isClassDecl d) ]
  , concatMap classDecls (ev ^. #dictTypes)
  , map instanceDecl (ev ^. #instances)
  ]
  where
    isClassDecl = \case
      DClass{}    -> True
      DInstance{} -> True
      _           -> False

    top d = case d of
      DFun _ n _ -> decl (moduleOf n) d
      _          -> d

    decl :: Text -> Decl -> Decl
    decl m d = case runIdentity (declParts (Identity . decl m) (Identity . expr m) d) of
      DFun s n clauses | Just ps <- Map.lookup (m, s) (ev ^. #abstracts) ->
        DFun s n [ Clause s' (map (PVar s') ps <> pats) r | Clause s' pats r <- clauses ]
      d' -> d'

    expr :: Text -> Expr -> Expr
    expr m e = case runIdentity (exprParts (Identity . decl m) (Identity . expr m) e) of
      EField s x f _ | Just (Record c fs) <- Map.lookup (m, s) (ev ^. #records) ->
        match s x c [ if f' == f then PVar s (old f) else PWild s | f' <- fs ] (EVar s (old f))
      EUpdate s x new _ | Just (Record c fs) <- Map.lookup (m, s) (ev ^. #records) ->
        let given = Map.fromList [ (f, v) | Field _ f v <- new ]
        in match s x c [ if Map.member f given then PWild s else PVar s (old f) | f <- fs ]
             (apply s (ECon s c) [ Map.findWithDefault (EVar s (old f)) f given | f <- fs ])
      EVar s n     -> used m s n
      EOp s n l r | not (isConName n), Map.member (m, s) (ev ^. #uses) -> apply s (used m s n) [l, r]
      EDo s ss     -> desugarDo (\s' x k -> apply s' (used m s bindName) [x, k]) ss
      EAnn s x t   ->
        let x' = case Map.lookup (m, s) (ev ^. #abstracts) of
              Just ps@(_ : _) -> ELam s (map (PVar s) ps) x
              _               -> x
        in apply s (EAnn s x' t) (map (dict s) (dictsAt m s))
      e'           -> e'

    dictsAt m s = case Map.lookup (m, s) (ev ^. #uses) of
      Nothing            -> []
      Just (UseDicts xs) -> xs
      Just (UseGroup i)  -> map DictParam (IntMap.findWithDefault [] i (ev ^. #groups))

    used m s n = case dictsAt m s of
      d : more | DictInst i args <- follow d, Just f <- Map.lookup (i, n) (ev ^. #methods) ->
        apply s (EVar s f) (map (dict s) (args <> more))
      all' -> apply s (EVar s n) (map (dict s) all')

    follow = \case
      DictRef i | Just d <- IntMap.lookup i (ev ^. #found) -> follow d
      d -> d

    dict :: Span -> Dict -> Expr
    dict s d = case follow d of
      DictRef _      -> panic "Primordial.Typecheck.Elaborate: a constraint without an instance"
      DictParam n    -> EVar s n
      DictInst n ds' -> apply s (EVar s n) (map (dict s) ds')
      DictSuper n d' -> EApp s (EVar s n) (dict s d')

    match s x c ps e = ECase s x [CaseAlt s (PCon s c ps) (Rhs s (Unguarded e) [])]

    -- No program can write this name, so it hides none of the variables in the new values.
    old f = Name ("." <> unName f)

    classDecls (DictType c supers ms) =
      DData noSpan (dictName c) [] [ConDecl noSpan (dictName c) [] (map (const (TTuple noSpan [])) parts)] []
        : [ function n [PCon noSpan (dictName c) [ if n' == n then PVar noSpan x else PWild noSpan | n' <- parts ]] (EVar noSpan x)
          | n <- parts ]
      where
        parts = map (superName c) supers <> ms
        x     = Name "x"

    instanceDecl (n, ps, c, supers, fs) = function n (map (PVar noSpan) ps) $
      apply noSpan (ECon noSpan (dictName c)) $
        map (dict noSpan) supers <> [ apply noSpan (EVar noSpan f) (map (EVar noSpan) ps) | f <- fs ]

    function n ps e = DFun noSpan n [Clause noSpan ps (Rhs noSpan (Unguarded e) [])]

apply :: Span -> Expr -> [Expr] -> Expr
apply s = foldl' (EApp s)

-- | The module that a top-level name is defined in.
moduleOf :: Name -> Text
moduleOf = \case
  Global m _ -> m
  _          -> mainModule
