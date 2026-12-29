{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Which variables an expression is certain to evaluate.
--
-- The language is lazy, but a thunk that is certain to be forced is a waste,
-- and a chain of them (an accumulator, say) overflows the stack when it is
-- finally forced. The code generator uses this analysis to evaluate such
-- expressions straight away instead.
--
-- The demand of an expression is the set of local variables that are
-- evaluated whenever the expression is evaluated to weak head normal form. An
-- expression that never returns demands everything ('Diverges'): evaluating
-- something else first can only change which error is reported.
--
-- Functions with a name (top-level or local) get a signature saying which
-- parameters they demand, found as a greatest fixed point over the whole
-- program, so self-recursive accumulators are recognised. This relies on core
-- variables being unique in a program.
module Primordial.Codegen.Strictness
  ( Demand(..)
  , Signatures
  , argDemands
  , demand
  , demands
  , noDemand
  , signatures
  ) where

import Primordial.Prelude

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set

import Primordial.Codegen.Core ( CPat(..)
                               , Core(..)
                               , forcesPat
                               , patBinds
                               , refutable
                               )

data Demand
  = Diverges
  | Demands (Set Int)
  deriving (Eq, Show)

-- | A named function: a global or a local variable.
type Fn = Either Text Int

-- | For each named function, whether it demands each of its parameters.
type Signatures = Map Fn [Bool]

noDemand :: Demand
noDemand = Demands Set.empty

demands :: Int -> Demand -> Bool
demands v = \case
  Diverges  -> True
  Demands s -> v `Set.member` s

-- | Both are evaluated.
both :: Demand -> Demand -> Demand
both (Demands a) (Demands b) = Demands (a <> b)
both _ _                     = Diverges

-- | One or the other is evaluated.
oneOf :: Demand -> Demand -> Demand
oneOf Diverges b              = b
oneOf a Diverges              = a
oneOf (Demands a) (Demands b) = Demands (a `Set.intersection` b)

without :: Set Int -> Demand -> Demand
without vs = \case
  Diverges  -> Diverges
  Demands s -> Demands (s `Set.difference` vs)

-- | The demand of an expression, given the demand of what runs if it fails
-- (see 'CAlt').
demand :: Signatures -> Demand -> Core -> Demand
demand sigs = go
  where
    go onFail = \case
      CLocal v     -> Demands (Set.singleton v)
      CGlobal _    -> noDemand
      CInt _       -> noDemand
      CStr _       -> noDemand
      CLam _ _     -> noDemand
      CCon _ _     -> noDemand
      CApp f as    -> foldl' both (closed f)
                        [ closed a | (True, a) <- zip (argDemands sigs f (length as)) as ]
      CLet v r b   ->
        let d = go onFail b
        in without (Set.singleton v) (if demands v d then both (closed r) d else d)
      CLetRec bs b -> without (Set.fromList (map fst bs)) (go onFail b)
      CPrim _ as   -> foldl' both noDemand (map closed as)
      CIf c t e    -> both (closed c) (oneOf (go onFail t) (go onFail e))
      CMatch v p b ->
        let d        = go onFail' b
            -- What runs on failure demands the names that the pattern gives to v if it demands v.
            onFail'  = if demands v onFail then both (Demands (Set.fromList (names p))) onFail else onFail
            viaAlias = any (`demands` d) (names p)
            d'       = without (patBinds p) d
            matched  = if refutable p then oneOf d' onFail else d'
        in if forcesPat p || viaAlias
             then both (Demands (Set.singleton v)) matched
             else matched
      CGuard c b   -> both (closed c) (oneOf (go onFail b) onFail)
      CAlt a b     -> go (go onFail b) a
      CFail        -> onFail
      CError _     -> Diverges
    -- The variables that are the matched value itself.
    names = \case
      CPBind i -> [i]
      CPAs i p -> i : names p
      _        -> []
    -- Subexpressions that cannot fail outwards.
    closed = go noDemand

-- | Whether a call of a function with this many arguments demands each of
-- them. Only a saturated call of a function with a signature demands any.
argDemands :: Signatures -> Core -> Int -> [Bool]
argDemands sigs f n = case f of
  CGlobal g -> look (Left g)
  CLocal v  -> look (Right v)
  _         -> none
  where
    none   = replicate n False
    look k = case Map.lookup k sigs of
      Just sig | length sig <= n -> take n (sig <> none)
      _                          -> none

-- | The signatures of every named function of a program.
signatures :: [(Text, Core)] -> Signatures
signatures globals = settle (Map.map (\(ps, _) -> map (const True) ps) fns)
  where
    fns = Map.fromList $
      concat [ [ (Left n, (ps, b)) | CLam ps b <- [c] ] <> localFns c | (n, c) <- globals ]
    settle sigs
      | sigs' == sigs = sigs
      | otherwise     = settle sigs'
      where
        sigs' = Map.map (\(ps, b) -> let d = demand sigs noDemand b in map (`demands` d) ps) fns

-- | The functions bound by @let@ inside an expression.
localFns :: Core -> [(Fn, ([Int], Core))]
localFns = \case
  CApp f as    -> concatMap localFns (f : as)
  CLam _ b     -> localFns b
  CLet v r b   -> named (v, r) <> localFns r <> localFns b
  CLetRec bs b -> concatMap named bs <> concatMap (localFns . snd) bs <> localFns b
  CCon _ as    -> concatMap localFns as
  CPrim _ as   -> concatMap localFns as
  CIf c t e    -> concatMap localFns [c, t, e]
  CMatch _ _ b -> localFns b
  CGuard c b   -> localFns c <> localFns b
  CAlt a b     -> localFns a <> localFns b
  _            -> []
  where
    named (v, r) = [ (Right v, (ps, b)) | CLam ps b <- [r] ]
