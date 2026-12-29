{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedLabels  #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Kinds: whether something in a type is a type itself, a row of effects, or a type
-- constructor that still has to be given those.
--
-- The kinds of the parameters of data types and synonyms are inferred from how
-- they are declared: a parameter is a row if it is marked as one (@data Eff {r} a@),
-- if it is the rest of a row, or if it is passed to a parameter that is a row. It is a
-- constructor if it is applied to something. It is a type otherwise, also if nothing says so.
-- How a type is used in other declarations or in signatures makes no difference.
--
-- This only finds out what the kinds are, and passes over contradictions. That nothing is
-- used as two kinds is checked where types are converted, in "Primordial.Typecheck.Infer".
module Primordial.Typecheck.Kinds
  ( Kind(..)
  , KindSig(..)
  , conKind
  , inferClassKinds
  , inferKinds
  , spine
  , varKinds
  ) where

import Primordial.Prelude

import Control.Lens ( (%~)
                    , (.~)
                    , (^.)
                    )

import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict    as Map

import Primordial.Syntax.AST
import Primordial.Syntax.Deps ( components
                              , typeCons
                              )

data Kind
  = KType
  | KRow
  | KFun Kind Kind
  | KVar Int  -- ^ not known yet; only while kinds are inferred
  deriving (Eq, Show)

-- | The kinds of the parameters of a type, and of what it is when it is given them.
-- For a synonym, that is anything, and for others a type.
data KindSig = KindSig
  { params :: [Kind]
  , result :: Kind
  } deriving (Eq, Generic, Show)

-- | The kind of a type constructor by itself.
conKind :: KindSig -> Kind
conKind (KindSig ps r) = foldr KFun r ps

-- * Inference

type Kinds = State (Int, IntMap Kind)

runKinds :: Kinds a -> a
runKinds m = evalState m (0, IntMap.empty)

newKind :: Kinds Kind
newKind = state (\(n, ks) -> (KVar n, (n + 1, ks)))

-- | What is known of a kind.
known :: Kind -> Kinds Kind
known = \case
  KVar i   -> gets (IntMap.lookup i . snd) >>= maybe (pure (KVar i)) known
  KFun a b -> KFun <$> known a <*> known b
  k        -> pure k

-- | The same, with types where nothing is known.
settled :: Kind -> Kinds Kind
settled k = known k <&> go
  where
    go = \case
      KVar _   -> KType
      KFun a b -> KFun (go a) (go b)
      k'       -> k'

same :: Kind -> Kind -> Kinds ()
same a b = ((,) <$> known a <*> known b) >>= \case
  (KVar i, KVar j) | i == j -> pass
  -- Unknown means a type in the end, so there is nothing to note. If it turns out to be a
  -- row elsewhere, that is what the error should say.
  (KVar _, KType)           -> pass
  (KType, KVar _)           -> pass
  (KVar i, k)               -> set i k
  (k, KVar i)               -> set i k
  (KFun a1 b1, KFun a2 b2)  -> same a1 a2 >> same b1 b2
  _                         -> pass
  where
    set i k = unless (i `within` k) $ modify (fmap (IntMap.insert i k))
    within i = \case
      KVar j   -> i == j
      KFun x y -> within i x || within i y
      _        -> False

-- | What the names in a type are.
data Known = Known
  { cons    :: Map Name Kind
  , vars    :: Map Name Kind
  , classes :: Map Name Kind
  } deriving (Generic)

-- | The kind of a type, from what is in it.
kindOf :: Known -> Type -> Kinds Kind
kindOf env = \case
  TVar _ v       -> named v (env ^. #vars)
  TCon _ n       -> named n (env ^. #cons)
  TApp _ f x     -> do
    kf <- kindOf env f
    kx <- kindOf env x
    r  <- newKind
    same kf (KFun kx r)
    pure r
  TFun _ a b     -> types [a, b]
  TTuple _ ts    -> types ts
  TList _ t      -> types [t]
  TRow _ _ rest  -> KRow <$ for_ rest (kindOf env >=> same KRow)
  TQual _ ctx t  -> traverse_ (constraintKind env) ctx >> kindOf env t
  where
    named n = maybe newKind pure . Map.lookup n
    types ts = KType <$ for_ ts (kindOf env >=> same KType)

constraintKind :: Known -> Pred -> Kinds ()
constraintKind env (Pred _ c t) = do
  k <- kindOf env t
  for_ (Map.lookup c (env ^. #classes)) (same k)

-- * Declarations

-- | A declaration of a type: its name, parameters, the types in it, and, for a
-- synonym, the type that it stands for.
data TypeDecl = TypeDecl Name [TypeParam] [Type] (Maybe Type)

-- | The kinds of the types that are declared, given those of the types they can refer
-- to besides each other.
inferKinds :: Map Name KindSig -> [Decl] -> Map Name KindSig
inferKinds others ds = foldl' inferGroup others (map fst (components nodes)) `Map.restrictKeys` declared
  where
    declared = Map.keysSet (Map.fromList [ (n, ()) | (_, n, _) <- nodes ])
    nodes    = [ (d, n, concatMap typeCons ts) | d@(TypeDecl n _ ts _) <- mapMaybe typeDecl ds ]
    typeDecl = \case
      DData _ n ps cons' _ -> Just (TypeDecl n ps (concat [ ts | ConDecl _ _ _ ts <- cons' ]) Nothing)
      DType _ n ps t    -> Just (TypeDecl n ps [t] (Just t))
      _                 -> Nothing

-- | Add declarations that refer to each other.
inferGroup :: Map Name KindSig -> [TypeDecl] -> Map Name KindSig
inferGroup others ds = runKinds $ do
  sigs <- for ds $ \(TypeDecl _ ps _ meaning) ->
    KindSig <$> for ps (\case { RowParam _ -> pure KRow; AnyParam _ -> newKind })
            <*> maybe (pure KType) (const newKind) meaning
  let names = Map.fromList (zip [ n | TypeDecl n _ _ _ <- ds ] sigs)
      env   = Known (Map.map conKind (Map.union names others)) Map.empty Map.empty
  for_ (zip ds sigs) $ \(TypeDecl _ ps ts meaning, KindSig ks r) -> do
    let inside = env & #vars %~ Map.union (Map.fromList (zip (map paramName ps) ks))
    for_ ts $ kindOf inside >=> same (if isJust meaning then r else KType)
  done <- for names $ \(KindSig ks r) -> KindSig <$> traverse settled ks <*> settled r
  pure (Map.union done others)

-- | The kind of what each class is about, from the superclasses and the types of the methods.
inferClassKinds :: Map Name KindSig -> [Decl] -> Map Name Kind
inferClassKinds sigs ds = foldl' group' Map.empty (map fst (components nodes))
  where
    nodes = [ (d, c, [ s | Pred _ s _ <- ctx <> concat [ ps | DSig _ _ (TQual _ ps _) <- body ] ]) | d@(DClass _ ctx c _ body) <- ds ]
    group' others grp = runKinds $ do
      own <- Map.fromList <$> sequence [ (,) c <$> newKind | DClass _ _ c _ _ <- grp ]
      let env = Known (Map.map conKind sigs) Map.empty (Map.union own others)
      for_ [ (ctx, k, v, body) | DClass _ ctx c v body <- grp, Just k <- [Map.lookup c own] ] $ \(ctx, k, v, body) -> do
        for_ ctx $ constraintKind (env & #vars .~ Map.singleton v k)
        for_ [ t | DSig _ _ t <- body ] $ \t -> do
          vs <- Map.fromList <$> traverse (\x -> (,) x <$> newKind) (typeVars t)
          kindOf (env & #vars .~ Map.insert v k vs) t >>= same KType
      done <- traverse settled own
      pure (Map.union done others)

-- | The kinds of the variables of a type, given that of the type, the kinds of classes, and
-- those of some variables that are known.
varKinds :: Map Name KindSig -> Map Name Kind -> Map Name Kind -> Kind -> Type -> Map Name Kind
varKinds sigs classKinds given want t = runKinds $ do
  vs <- Map.fromList <$> traverse (\x -> (,) x <$> newKind) (typeVars t)
  let env = Known (Map.map conKind sigs) (Map.union given vs) classKinds
  kindOf env t >>= same want
  traverse settled (env ^. #vars)

-- | A type and what it is applied to.
spine :: Type -> (Type, [Type])
spine = go []
  where
    go acc = \case
      TApp _ f x -> go (x : acc) f
      t          -> (t, acc)
