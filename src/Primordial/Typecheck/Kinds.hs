{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedLabels  #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Kinds: whether something in a type is a type itself or a row of effects.
--
-- The kinds of the parameters of data types and synonyms are inferred from how
-- they are declared: a parameter is a row if it is marked as one (@data Eff {r} a@),
-- if it is the rest of a row, or if it is passed to a parameter that is a row. It is a
-- type otherwise, also if nothing says so. How a type is used in other declarations or in
-- signatures makes no difference.
--
-- This only finds out what the kinds are. That a parameter isn't used as both is
-- checked where types are converted, in "Primordial.Typecheck.Infer".
module Primordial.Typecheck.Kinds
  ( Kind(..)
  , KindSig(..)
  , inferKinds
  , rowVars
  , spine
  ) where

import Primordial.Prelude

import Control.Lens ( (^.) )

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set

import Primordial.Syntax.AST
import Primordial.Syntax.Deps ( components
                              , typeCons
                              )

data Kind = KType | KRow
  deriving (Eq, Show)

-- | The kinds of the parameters of a type, and of what it is when it is given them. Only
-- a synonym can be a row.
data KindSig = KindSig
  { params :: [Kind]
  , result :: Kind
  } deriving (Eq, Generic, Show)

-- | A declaration of a type: its name, parameters, the types in it, and, for a
-- synonym, the type that it stands for.
data TypeDecl = TypeDecl Name [TypeParam] [Type] (Maybe Type)

-- | The kinds of the types that are declared, given those of the types they can refer
-- to besides each other.
inferKinds :: Map Name KindSig -> [Decl] -> Map Name KindSig
inferKinds known ds = foldl' inferGroup known (map fst (components nodes)) `Map.restrictKeys` declared
  where
    declared = Set.fromList [ n | (_, n, _) <- nodes ]
    nodes    = [ (d, n, concatMap typeCons ts) | d@(TypeDecl n _ ts _) <- mapMaybe typeDecl ds ]
    typeDecl = \case
      DData _ n ps cons _ -> Just (TypeDecl n ps (concat [ ts | ConDecl _ _ _ ts <- cons ]) Nothing)
      DType _ n ps t    -> Just (TypeDecl n ps [t] (Just t))
      _                 -> Nothing

-- | Add declarations that refer to each other. Everything counts as a type at first, and
-- rows are added until no more are found.
inferGroup :: Map Name KindSig -> [TypeDecl] -> Map Name KindSig
inferGroup known ds = go (Map.union (Map.fromList (map start ds)) known)
  where
    start (TypeDecl n ps _ _) = (n, KindSig (map (const KType) ps) KType)
    go sigs
      | sigs' == sigs = sigs
      | otherwise     = go sigs'
      where
        sigs'  = foldl' addArgs (Map.union (Map.fromList (map (step sigs) ds)) sigs) (concatMap (rowArgs sigs) ds)
    names = Set.fromList [ n | TypeDecl n _ _ _ <- ds ]

    step sigs d@(TypeDecl n ps _ meaning) =
      ( n
      , KindSig [ kindIf (paramName p `Set.member` rows) | p <- ps ]
                (kindIf (maybe False (isRow sigs rows) meaning))
      )
      where rows = rowsOf sigs d

    -- The parameters that are known to be rows.
    rowsOf sigs (TypeDecl n ps ts _) = Set.fromList [ v | RowParam v <- ps ]
      <> Set.fromList [ paramName p | (p, KRow) <- zip ps (foldMap (^. #params) (Map.lookup n sigs)) ]
      <> foldMap (rowVars sigs) ts

    -- Where a type of the group is given a row, with the number of the argument.
    rowArgs sigs d@(TypeDecl _ _ ts _) =
      [ (n, i)
      | (TCon _ n, args) <- concatMap applications ts
      , n `Set.member` names
      , (i, a) <- zip [0 :: Int ..] args
      , isRow sigs (rowsOf sigs d) a
      ]
    addArgs sigs (n, i) = Map.adjust (\(KindSig ps r) -> KindSig (zipWith (mark i) [0 ..] ps) r) n sigs
    mark i j k = if i == j then KRow else k
    kindIf b   = if b then KRow else KType

-- | Whether a type is a row, given the variables that are.
isRow :: Map Name KindSig -> Set Name -> Type -> Bool
isRow sigs rows = \case
  TRow{}   -> True
  TVar _ v -> v `Set.member` rows
  t        -> case spine t of
    (TCon _ n, _) -> map (^. #result) (Map.lookup n sigs) == Just KRow
    _             -> False

-- | The variables of a type that have to be rows, because of where they are.
rowVars :: Map Name KindSig -> Type -> Set Name
rowVars sigs = go KType
  where
    go want = \case
      TVar _ v    -> if want == KRow then Set.singleton v else mempty
      TCon _ _    -> mempty
      TFun _ a b  -> go KType a <> go KType b
      TTuple _ ts -> foldMap (go KType) ts
      TList _ t   -> go KType t
      TRow _ _ r  -> foldMap (go KRow) r
      TQual _ _ t -> go KType t
      t@TApp{}    -> case spine t of
        (TCon _ n, args) -> fold (zipWith go (foldMap (^. #params) (Map.lookup n sigs) <> repeat KType) args)
        (_, args)        -> foldMap (go KType) args

-- | Everything in a type that is applied to arguments, with them.
applications :: Type -> [(Type, [Type])]
applications = \case
  TVar _ _    -> []
  TCon _ _    -> []
  TFun _ a b  -> applications a <> applications b
  TTuple _ ts -> concatMap applications ts
  TList _ t   -> applications t
  TRow{}      -> []
  TQual _ _ t -> applications t
  t@TApp{}    -> let (h, args) = spine t in (h, args) : concatMap applications args

-- | A type and what it is applied to.
spine :: Type -> (Type, [Type])
spine = go []
  where
    go acc = \case
      TApp _ f x -> go (x : acc) f
      t          -> (t, acc)
