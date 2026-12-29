{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Types as the type checker sees them, and how to show them.
module Primordial.Typecheck.Types
  ( Scheme(..)
  , Ty(..)
  , TyPred(..)
  , metasOf
  , monoScheme
  , renderScheme
  , renderTys
  , tyBool
  , tyChar
  , tyFun
  , tyInt
  , tyList
  , tyRow
  , tyString
  , tyTuple
  , unwindApp
  ) where

import Primordial.Prelude

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set
import qualified Data.Text       as T

import Primordial.Syntax.AST ( Name( Global, Name )
                             , preludeModule
                             , unName
                             )

-- | A monotype.
--
-- Function, list and tuple types are applications of the type constructors
-- @->@, @[]@ and @(,)@, @(,,)@, ... (the empty tuple is @()@), so that unification
-- needs no special cases for them.
data Ty
  = TyMeta Int         -- ^ a unification variable
  | TyRigid Name Int   -- ^ a variable from a type signature, in scope of its binding
  | TyBound Name       -- ^ a variable bound by a 'Scheme'; only inside one
  | TyCon Name
  | TyApp Ty Ty
  | TyRow (Set Name) (Maybe Ty)
    -- ^ a row of effects: these, and those of the rest if there is one. Make
    -- them with 'tyRow'. The rest is a variable once 'Primordial.Typecheck.Monad.resolve'd.
  deriving (Eq, Show)

-- | That a type has an instance of a class.
data TyPred = TyPred Name Ty
  deriving (Eq, Show)

-- | A type quantified over the named variables, with the constraints on them.
data Scheme = Forall [Name] [TyPred] Ty
  deriving (Eq, Show)

monoScheme :: Ty -> Scheme
monoScheme = Forall [] []

tyInt, tyChar, tyString, tyBool :: Ty
tyInt    = TyCon (Name "Int")
tyChar   = TyCon (Name "Char")
tyString = TyCon (Name "String")
tyBool   = TyCon (Name "Bool")

tyFun :: Ty -> Ty -> Ty
tyFun a = TyApp (TyApp (TyCon (Name "->")) a)

tyList :: Ty -> Ty
tyList = TyApp (TyCon (Name "[]"))

-- | A row of effects. Rows are sets, so merging what is known of the rest is a
-- union, and a row of nothing but a rest is the rest.
tyRow :: Set Name -> Maybe Ty -> Ty
tyRow ls = \case
  Just (TyRow ms rest) -> tyRow (Set.union ls ms) rest
  Just rest | Set.null ls -> rest
  rest -> TyRow ls rest

-- | The type of a tuple: @()@ for none (never one).
tyTuple :: [Ty] -> Ty
tyTuple ts = foldl' TyApp (TyCon (tupleName (length ts))) ts

tupleName :: Int -> Name
tupleName 0 = Name "()"
tupleName n = Name ("(" <> T.replicate (n - 1) "," <> ")")

-- | A type constructor or variable applied to arguments, as a head and a list.
unwindApp :: Ty -> (Ty, [Ty])
unwindApp = go []
  where
    go args = \case
      TyApp f x -> go (x : args) f
      t         -> (t, args)

-- | The unification variables of a type, in order of first occurrence.
metasOf :: Ty -> [Int]
metasOf = ordNub . go
  where
    go = \case
      TyMeta i  -> [i]
      TyApp f x -> go f <> go x
      TyRow _ r -> foldMap go r
      _         -> []

-- * Rendering

-- | Show several types together, naming their unification variables
-- consistently (@t1@, @t2@, ...) across all of them, and with the module of types that
-- have the same name as another.
renderTys :: [Ty] -> [Text]
renderTys ts = map (renderWith name (typeNames ts)) ts
  where
    metas = ordNub (concatMap metasOf ts)
    names = Map.fromList (zip metas [ 1 :: Int .. ])
    name :: Int -> Text
    name i = "t" <> show (Map.findWithDefault 0 i names)

-- | Show a scheme, naming its quantified variables as they were written (or
-- @a@, @b@, ... when generalised from inference).
renderScheme :: Scheme -> Text
renderScheme (Forall vs ps t)
  | null vs   = body
  | otherwise = "forall " <> T.unwords (map unName vs) <> ". " <> context <> body
  where
    body    = renderWith metaName (typeNames [t]) t
    context = case [ unName c <> " " <> renderWith metaName (typeNames [t]) p | TyPred c p <- ps ] of
      []  -> ""
      [p] -> p <> " => "
      ps' -> "(" <> T.intercalate ", " ps' <> ") => "
    metaName :: Int -> Text
    metaName i = "t" <> show i

-- | How to write type constructors so that those of some types can be told apart.
typeNames :: [Ty] -> Name -> Text
typeNames ts n
  | Set.size (Set.filter ((== unName n) . unName) cons) > 1 = case n of
      Global m t -> m <> "." <> t
      _          -> preludeModule <> "." <> unName n
  | otherwise = unName n
  where
    cons = foldMap go ts
    go = \case
      TyCon c    -> Set.singleton c
      TyApp f x  -> go f <> go x
      TyRow ls r -> ls <> foldMap go r
      _          -> mempty

renderWith :: (Int -> Text) -> (Name -> Text) -> Ty -> Text
renderWith meta typeName = go (0 :: Int)
  where
    -- Precedences: 0 anything, 1 function argument, 2 type argument.
    go p t = case unwindApp t of
      (TyCon (Name "->"), [a, b]) ->
        parensIf (p > 0) (go 1 a <> " -> " <> go 0 b)
      (TyCon (Name "[]"), [a]) ->
        "[" <> go 0 a <> "]"
      (TyCon (Name n), args)
        | isTupleName n, length args == tupleArity n, n /= "()" ->
            "(" <> T.intercalate ", " (map (go 0) args) <> ")"
      (h, []) -> atom h
      (h, args) ->
        parensIf (p > 1) (T.unwords (atom' h : map (go 2) args))
    atom = \case
      TyMeta i    -> meta i
      TyRigid n _ -> unName n
      TyBound n   -> unName n
      TyCon n     -> typeName n
      TyRow ls r  -> "{" <> T.intercalate ", " (map typeName (Set.toList ls))
        <> maybe "" ((" | " <>) . go 0) r <> "}"
      t@(TyApp _ _) -> "(" <> go 0 t <> ")"
    atom' h = case h of
      TyApp _ _ -> "(" <> go 0 h <> ")"
      _         -> atom h
    parensIf b s = if b then "(" <> s <> ")" else s
    isTupleName n = n == "()" || ("(," `T.isPrefixOf` n)
    tupleArity n
      | n == "()" = 0
      | otherwise = T.length n - 1
