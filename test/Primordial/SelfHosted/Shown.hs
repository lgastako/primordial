{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators     #-}

-- | The syntax trees and types of the Haskell compiler, printed as the language shows its own.
module Primordial.SelfHosted.Shown
  ( Shown(..)
  , difference
  ) where

import Primordial.Prelude

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set
import qualified Data.Text       as T
import qualified Numeric         as N

import Primordial.Codegen.Core    ( CPat(..)
                                  , Core(..)
                                  , Prim(..)
                                  )
import Primordial.Syntax.AST
import Primordial.Typecheck.Types ( Scheme(..)
                                  , Ty(..)
                                  , TyPred(..)
                                  )

-- | What a derived @Show@ in the language makes of a value, also as the argument of a constructor.
class Shown a where
  shown, shownArg :: a -> Text
  default shown :: (Generic a, ShownCons (Rep a)) => a -> Text
  shown x = case consOf (from x) of
    (c, as) -> T.unwords (c : as)
  default shownArg :: (Generic a, ShownCons (Rep a)) => a -> Text
  shownArg x = case consOf (from x) of
    (c, []) -> c
    _       -> "(" <> shown x <> ")"

-- | The constructor of a value and its arguments.
class ShownCons f where consOf :: f p -> (Text, [Text])
class ShownArgs f where argsOf :: f p -> [Text]

instance ShownCons f => ShownCons (D1 c f) where consOf (M1 x) = consOf x
instance (ShownCons f, ShownCons g) => ShownCons (f :+: g) where
  consOf (L1 x) = consOf x
  consOf (R1 x) = consOf x
instance (Constructor c, ShownArgs f) => ShownCons (C1 c f) where consOf m@(M1 x) = (cs (conName m), argsOf x)
instance ShownArgs U1 where argsOf U1 = []
instance (ShownArgs f, ShownArgs g) => ShownArgs (f :*: g) where argsOf (x :*: y) = argsOf x <> argsOf y
instance Shown a => ShownArgs (S1 c (K1 i a)) where argsOf (M1 (K1 x)) = [shownArg x]

instance Shown Module
instance Shown Header
instance Shown Import
instance Shown ImportList
instance Shown Entity
instance Shown Decl
instance Shown TypeParam
instance Shown ConDecl
instance Shown Assoc
instance Shown OpFixity
instance Shown Clause
instance Shown Rhs
instance Shown Body
instance Shown Guard
instance Shown Type
instance Shown Pred
instance Shown Pat
instance Shown Expr
instance Shown Stmt
instance Shown CaseAlt
instance Shown Literal
instance Shown Name
instance Shown Span
instance Shown Bool
instance Shown a => Shown (Field a)
instance Shown a => Shown (OpItem a)
instance Shown a => Shown (Maybe a)

instance Shown Prim
instance Shown CPat
instance Shown Core

instance Shown Int64 where
  shown      = show
  shownArg n = if n < 0 then "(" <> shown n <> ")" else shown n

-- | Strings are their bytes in Core.
instance Shown ByteString where
  shown    = shown . (cs :: ByteString -> Text)
  shownArg = shown

instance Shown Scheme where
  shown (Forall vs ps t) = T.unwords ["Forall", shownArg vs, shownArg ps, shownArg t]
  shownArg s             = "(" <> shown s <> ")"

instance Shown TyPred where
  shown (TyPred c t) = T.unwords ["TyPred", shownArg c, shownArg t]
  shownArg p         = "(" <> shown p <> ")"

instance Shown Ty where
  shown t = T.unwords $ case t of
    TyMeta i     -> ["TyMeta", shownArg i]
    TyRigid n i  -> ["TyRigid", shownArg n, shownArg i]
    TyBound n    -> ["TyBound", shownArg n]
    TyCon n      -> ["TyCon", shownArg n]
    TyApp f x    -> ["TyApp", shownArg f, shownArg x]
    TyRow ls r   -> ["TyRow", shownArg ls, shownArg r]
  shownArg t = "(" <> shown t <> ")"

instance (Shown k, Shown v) => Shown (Map k v) where
  shown m    = "Map.fromList " <> shown (Map.toList m)
  shownArg m = "(" <> shown m <> ")"

instance Shown a => Shown (Set a) where
  shown s    = "Set.fromList " <> shown (Set.toList s)
  shownArg s = "(" <> shown s <> ")"

instance Shown Pos where
  shown (Pos l k)  = "Place " <> shownArg l <> " " <> shownArg k
  shownArg p       = "(" <> shown p <> ")"

instance Shown Int where
  shown      = show
  shownArg n = if n < 0 then "(" <> shown n <> ")" else shown n

-- | The smallest 'Int' stands for the number that is only allowed after a minus sign.
instance Shown Integer where
  shown n    = show (fromInteger n :: Int)
  shownArg n = if fromInteger n < (0 :: Int) then "(" <> shown n <> ")" else shown n

instance Shown Char where
  shown c  = "'" <> escaped '\'' c <> "'"
  shownArg = shown

instance Shown Text where
  shown t  = "\"" <> T.concatMap (escaped '"') t <> "\""
  shownArg = shown

instance Shown a => Shown [a] where
  shown xs = "[" <> T.intercalate ", " (map shown xs) <> "]"
  shownArg = shown

instance (Shown a, Shown b, Shown c) => Shown (a, b, c) where
  shown (x, y, z) = "(" <> shown x <> ", " <> shown y <> ", " <> shown z <> ")"
  shownArg        = shown

instance (Shown a, Shown b) => Shown (a, b) where
  shown (x, y) = "(" <> shown x <> ", " <> shown y <> ")"
  shownArg     = shown

escaped :: Char -> Char -> Text
escaped quote c
  | c == quote || c == '\\' = T.pack ['\\', c]
  | c == '\n'               = "\\n"
  | c == '\t'               = "\\t"
  | c == '\r'               = "\\r"
  | c == '\0'               = "\\0"
  | c < ' ' || c == '\DEL'  = "\\u{" <> cs (N.showHex (ord c) "") <> "}"
  | otherwise               = T.singleton c

-- | Where two texts differ, with something of what is before that.
difference :: Text -> Text -> Text
difference a b = case T.commonPrefixes a b of
  Just (same, a', b') -> T.takeEnd 150 same <> "\n found:    " <> T.take 150 a' <> "\n expected: " <> T.take 150 b'
  Nothing             -> "found: " <> T.take 300 a <> "\nexpected: " <> T.take 300 b
