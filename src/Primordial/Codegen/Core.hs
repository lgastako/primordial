{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The core language the code generator works on: a small, untyped,
-- strict lambda calculus with constructors, primitive operations and an
-- explicit pattern-matching construct.
--
-- Pattern matching uses /failure continuations/ in the style of "fatbar":
-- 'CMatch' and 'CGuard' jump to the second operand of the nearest enclosing
-- 'CAlt' (that they are in the first operand of) when they fail.
module Primordial.Codegen.Core
  ( Core(..)
  , CPat(..)
  , Prim(..)
  , freeLocals
  , globalRefs
  ) where

import Primordial.Prelude

import qualified Data.Set as Set

data Prim
  = PAdd | PSub | PMul | PDiv | PMod | PNeg
  | PEq | PNe | PLt | PLe | PGt | PGe
  | PBitAnd | PBitOr | PShl | PShr
  | PStrLen | PStrAt | PStrFromList | PStrSlice | PStrAppend
  deriving (Eq, Show)

data CPat
  = CPAny
  | CPBind !Int
  | CPInt !Int64
  | CPStr !ByteString
  | CPCon !Int !Bool [CPat]  -- ^ tag, whether the tag needs testing, fields
  deriving (Eq, Show)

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
  deriving (Eq, Show)

patBinds :: CPat -> Set Int
patBinds = \case
  CPBind i    -> Set.singleton i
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

-- | The globals an expression refers to.
globalRefs :: Core -> Set Text
globalRefs = \case
  CGlobal n      -> Set.singleton n
  CApp f as      -> foldMap globalRefs (f : as)
  CLam _ b       -> globalRefs b
  CLet _ r b     -> globalRefs r <> globalRefs b
  CLetRec bs b   -> foldMap (globalRefs . snd) bs <> globalRefs b
  CCon _ as      -> foldMap globalRefs as
  CPrim _ as     -> foldMap globalRefs as
  CIf c t e      -> foldMap globalRefs [c, t, e]
  CMatch _ _ b   -> globalRefs b
  CGuard c b     -> globalRefs c <> globalRefs b
  CAlt a b       -> globalRefs a <> globalRefs b
  _              -> mempty
