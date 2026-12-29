{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the type checker has found out about records, written into the program.
--
-- Which record @m.text@ and @m { text = x }@ mean depends on the type of @m@. Once
-- "Primordial.Typecheck.Infer" has decided that, they are replaced by a @case@ with
-- the record's constructor, so no later pass has to know about types or records.
module Primordial.Typecheck.Records
  ( Chosen
  , Record(..)
  , elaborate
  , moduleOf
  ) where

import Primordial.Prelude

import qualified Data.Map.Strict as Map

import Primordial.Syntax.AST

-- | A constructor and the names of its fields, in order.
data Record = Record Name [Name]
  deriving (Eq, Show)

-- | The record that each access or update is about, by where it is: the module of the
-- definition, because positions in different modules can be the same, and the span.
type Chosen = Map (Text, Span) Record

elaborate :: Chosen -> Module -> Module
elaborate chosen (Module header is ds) = Module header is (map top ds)
  where
    top d = case d of
      DFun _ n _ -> runIdentity (declExprs (Identity . rewrite (moduleOf n)) d)
      _          -> d

    rewrite m e = case runIdentity (subExprs (Identity . rewrite m) e) of
      EField s x f _ | Just (Record c fs) <- Map.lookup (m, s) chosen ->
        match s x c [ if f' == f then PVar s (old f) else PWild s | f' <- fs ] (EVar s (old f))
      EUpdate s x new _ | Just (Record c fs) <- Map.lookup (m, s) chosen ->
        let given = Map.fromList [ (f, v) | Field _ f v <- new ]
        in match s x c [ if Map.member f given then PWild s else PVar s (old f) | f <- fs ]
             (foldl' (EApp s) (ECon s c) [ Map.findWithDefault (EVar s (old f)) f given | f <- fs ])
      e' -> e'

    match s x c ps result = ECase s x [CaseAlt s (PCon s c ps) (Rhs s (Unguarded result) [])]

    -- No program can write this name, so it hides none of the variables in the new values.
    old f = Name ("." <> unName f)

-- | The module that a top-level name is defined in.
moduleOf :: Name -> Text
moduleOf = \case
  Global m _ -> m
  _          -> mainModule
