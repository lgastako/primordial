{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedLabels  #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Catch-alls that take in constructors which are new.
--
-- A catch-all covers whatever constructors are left, so when one is added to a type, every
-- catch-all over that type handles it from then on, and nobody is asked whether that is
-- right. So when a program is a new version of another, the matches that both have must
-- name the constructors that the old version didn't have. Naming one is also how to say that it
-- should be treated like the rest. In the version after that it isn't new any more.
--
-- Of the old version only the declarations matter, so it is enough if it can be parsed.
--
-- Types are the same if their names and modules are. Only constructors in patterns count, and
-- not what guards compare. A match in a top-level definition or an instance that the old
-- version didn't have was written for the type as it is now, so it is left alone.
module Primordial.Typecheck.NewConstructors
  ( Old
  , checkNewConstructors
  , oldVersion
  ) where

import Primordial.Prelude

import Control.Lens ( (^.) )
import Data.List    ( nub )

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set
import qualified Data.Text       as T

import Primordial.Syntax.AST
import Primordial.Typecheck.Exhaustive ( ConEnv
                                       , ExhaustiveError( ExhaustiveError )
                                       , SPat(..)
                                       , conEnvOf
                                       , siblingsOf
                                       , simplify
                                       , specialise
                                       )

-- | What there is to know about the old version.
data Old = Old
  { types       :: Map (Text, Text) (Set Text)  -- ^ by module and name: the constructors
  , definitions :: Set (Text, Text)             -- ^ by module: see 'definitionName'
  } deriving (Eq, Generic, Show)

-- | From the modules of the old version, as they were parsed.
oldVersion :: [Module] -> Old
oldVersion ms = Old
  { types       = Map.fromList
      [ ((nameOfModule m, unName n), Set.fromList [ unName c | ConDecl _ c _ _ <- cds ])
      | m <- ms, DData _ n _ cds _ <- moduleDecls m ]
  , definitions = Set.fromList
      [ (nameOfModule m, n) | m <- ms, Just n <- map definitionName (moduleDecls m) ]
  }

-- | A name for what can have matches in it, among those of its module.
definitionName :: Decl -> Maybe Text
definitionName = \case
  DFun _ n _            -> Just (unName n)
  DClass _ _ c _ _      -> Just ("class " <> unName c)
  DInstance _ _ _ c t _ -> Just ("instance " <> unName c <> " " <> headOf t)
  _                     -> Nothing
  where
    headOf = \case
      TCon _ n   -> unName n
      TApp _ t _ -> headOf t
      TList _ _  -> "[]"
      TTuple _ ts -> "(" <> T.replicate (length ts - 1) "," <> ")"
      _          -> ""

-- | The catch-alls in resolved definitions that take in a new constructor, in source order.
checkNewConstructors :: Old -> Module -> [ExhaustiveError]
checkNewConstructors old (Module _ _ ds)
  | Map.null added = []
  | otherwise      = sortOn (\(ExhaustiveError s _) -> spanStart s) (concatMap top ds)
  where
    env = conEnvOf ds

    -- The new constructors, with their types.
    added :: Map Name Name
    added = Map.fromList
      [ (c, t)
      | DData _ t@(Global m n) _ cds _ <- ds
      , Just before <- [ Map.lookup (m, n) (old ^. #types) ]
      , ConDecl _ c _ _ <- cds
      , unName c `Set.notMember` before
      ]

    top d = case definitionName d of
      Just n | (moduleOfDecl d, n) `Set.member` (old ^. #definitions) -> decl d
      _                                                               -> []

    moduleOfDecl = \case
      DFun _ (Global m _) _       -> m
      DClass _ _ (Global m _) _ _ -> m
      DInstance _ m _ _ _ _       -> m
      _                           -> mainModule

    decl d = own <> getConst (declParts (Const . decl) (Const . expr) d)
      where
        own = case d of
          DFun _ _ clauses -> match [ (s, ps) | Clause s ps _ <- clauses ]
          _                -> []

    expr e = own <> getConst (exprParts (Const . decl) (Const . expr) e)
      where
        own = case e of
          ECase _ _ as -> match [ (patSpan p, [p]) | CaseAlt _ p _ <- as ]
          _            -> []

    match rows =
      [ ExhaustiveError s (message t (Set.toList names))
      | ((s, t), names) <- Map.toList . Map.fromListWith Set.union $
          [ ((s, t), Set.singleton c)
          | (s, c) <- takenIn env (`Map.member` added) [ (s, map simplify ps) | (s, ps) <- rows ]
          , Just t <- [ Map.lookup c added ]
          ]
      ]

    message t names = case map (\c -> "'" <> unName c <> "'") names of
      [c]   -> c <> " is new in the type " <> unName t <> ", and this catch-all takes it in\n  (write a case for "
                <> c <> " before it, also if that does the same)"
      many' -> T.intercalate ", " many' <> " are new in the type " <> unName t
                <> ", and this catch-all takes them in\n  (write a case for each before it, also if that does the same)"

-- | Which rows of a match take in new constructors without naming them. A column counts only
-- if some row takes its values apart, with a constructor of the same type.
takenIn :: ConEnv -> (Name -> Bool) -> [(Span, [SPat])] -> [(Span, Name)]
takenIn env new = go
  where
    go rows = case mapMaybe (\(_, ps) -> head ps) rows of
      []     -> []
      firsts ->
        let used     = ordNub [ (c, length ps) | SCon c ps <- firsts ]
            literals = nub [ l | SLit l <- firsts ]
            rest     = [ (s, ps) | (s, SWild : ps) <- rows ]
            siblings = concatMap (\(c, k) -> map fst (siblingsOf env c k)) (take 1 used)
            left     = filter (`notElem` map fst used) siblings
            here     = [ (s, c) | (s, _) <- take 1 rest, c <- left, new c ]
        in here
             <> concat [ go (narrow (specialise c k)) | (c, k) <- used ]
             <> concat [ go [ (s, ps) | (s, p : ps) <- rows, p `elem` [SWild, SLit l] ] | l <- literals ]
             <> (if null used || not (null left) then go rest else [])
      where
        narrow f = mapMaybe (\(s, ps) -> (,) s <$> f ps) rows
