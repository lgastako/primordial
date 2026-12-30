{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The core language the code generator works on: a small, untyped, lazy
-- lambda calculus with constructors, primitive operations and an explicit
-- pattern-matching construct.
--
-- Arguments, constructor fields and @let@ bindings are evaluated when they are
-- needed, and at most once. Primitive operations evaluate all their operands,
-- and matching evaluates as much of a value as the pattern looks at.
--
-- Pattern matching uses /failure continuations/ in the style of "fatbar":
-- 'CMatch' and 'CGuard' jump to the second operand of the nearest enclosing
-- 'CAlt' (that they are in the first operand of) when they fail.
module Primordial.Codegen.Core
  ( Core(..)
  , CPat(..)
  , Prim(..)
  , alt
  , forcesPat
  , freeLocals
  , patBinds
  , refutable
  ) where

import Primordial.Prelude

import qualified Data.Set as Set

data Prim
  = PAdd | PSub | PMul | PDiv | PMod | PNeg
  | PEq | PNe | PLt | PLe | PGt | PGe
  | PBitAnd | PBitOr | PShl | PShr
  | PSeq                     -- ^ evaluate the first, return the second
  | PStrLen | PStrAt | PStrFromList | PStrSlice | PStrAppend
  deriving (Eq, Generic, Show)

data CPat
  = CPAny
  | CPBind !Int
  | CPAs !Int CPat           -- ^ bind the value, and match it
  | CPInt !Int64
  | CPStr !ByteString
  | CPCon !Int !Bool [CPat]  -- ^ tag, whether the tag needs testing, fields
  deriving (Eq, Generic, Show)

data Core
  = CLocal !Int
  | CGlobal !Text
  | CInt !Int64
  | CStr !ByteString
  | CApp Core [Core]
  | CLam [Int] Core
  | CLet !Int Core Core
  | CLetRec [(Int, Core)] Core
  | CCon !Int [Core]
  | CPrim Prim [Core]
  | CIf Core Core Core
  | CMatch !Int CPat Core
  | CGuard Core Core
  | CAlt Core Core
  | CFail
  | CError !Text
  deriving (Eq, Generic, Show)

-- | The variables a pattern binds.
patBinds :: CPat -> Set Int
patBinds = \case
  CPBind i    -> Set.singleton i
  CPAs i p    -> Set.insert i (patBinds p)
  CPCon _ _ s -> foldMap patBinds s
  _           -> mempty

-- | The local variables an expression refers to but does not bind.
freeLocals :: Core -> Set Int
freeLocals = \case
  CLocal i       -> Set.singleton i
  CGlobal _      -> mempty
  CInt _         -> mempty
  CStr _         -> mempty
  CApp f as      -> foldMap freeLocals (f : as)
  CLam ps b      -> freeLocals b `Set.difference` Set.fromList ps
  CLet i r b     -> freeLocals r <> Set.delete i (freeLocals b)
  CLetRec bs b   -> (foldMap (freeLocals . snd) bs <> freeLocals b)
                      `Set.difference` Set.fromList (map fst bs)
  CCon _ as      -> foldMap freeLocals as
  CPrim _ as     -> foldMap freeLocals as
  CIf c t e      -> foldMap freeLocals [c, t, e]
  CMatch v p b   -> Set.insert v (freeLocals b `Set.difference` patBinds p)
  CGuard c b     -> freeLocals c <> freeLocals b
  CAlt a b       -> freeLocals a <> freeLocals b
  CFail          -> mempty
  CError _       -> mempty

-- | Whether matching a pattern evaluates the value it is matched against.
forcesPat :: CPat -> Bool
forcesPat = \case
  CPAny     -> False
  CPBind _  -> False
  CPAs _ p  -> forcesPat p
  CPInt _   -> True
  CPStr _   -> True
  CPCon {}  -> True

-- | Whether a pattern can fail to match.
refutable :: CPat -> Bool
refutable = \case
  CPAny            -> False
  CPBind _         -> False
  CPAs _ p         -> refutable p
  CPInt _          -> True
  CPStr _          -> True
  CPCon _ multi ps -> multi || any refutable ps

-- | Try the first expression, and the second if it fails. When the first
-- cannot fail, that is just the first.
alt :: Core -> Core -> Core
alt a b
  | canFail a = CAlt a b
  | otherwise = a
  where
    canFail = \case
      CFail        -> True
      CGuard _ _   -> True
      CMatch _ p e -> refutable p || canFail e
      CLet _ _ e   -> canFail e
      CLetRec _ e  -> canFail e
      CAlt _ e     -> canFail e
      _            -> False
