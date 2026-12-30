{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedLabels  #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The inference monad and the machinery under it: fresh variables,
-- levels, substitution, unification, instantiation and generalisation.
--
-- Generalisation uses levels (as in OCaml) rather than scanning the
-- environment: every unification variable remembers the let-nesting depth
-- it was created at, and binding a variable to a type lowers the levels of
-- the variables inside it. At the end of a binding group, the variables
-- deeper than the enclosing level are exactly the ones nothing outside can
-- see, so those are the ones to quantify.
--
-- Rigid variables (from type signatures) get levels too. A rigid variable
-- may only be bound into variables created at its own level or deeper, which
-- is what stops it escaping the binding whose signature introduced it.
module Primordial.Typecheck.Monad
  ( ClassInfo(..)
  , ConInfo(..)
  , Env(..)
  , Pending(..)
  , Given(..)
  , Infer
  , InstInfo(..)
  , St
  , TypeError(..)
  , TypeInfo(..)
  , Wanted(..)
  , attempt
  , emptyEnv
  , freshMeta
  , generalize
  , evidence
  , freshId
  , place
  , quantify
  , inLevel
  , levelOf
  , lowerTo
  , postpone
  , replaceBound
  , takePending
  , takeWanted
  , want
  , wantAgain
  , instantiate
  , report
  , resolve
  , openFor
  , openRow
  , runInfer
  , skolemize
  , unify
  , zonk
  , foundErrors
  ) where

import Primordial.Prelude hiding ( TypeError )

import Control.Lens ( (%~)
                    , (.~)
                    , (^.)
                    )

import Data.List ( zip3 )

import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict    as Map
import qualified Data.Set           as Set
import qualified Data.Text          as T

import Primordial.Syntax.AST   ( Name( Name )
                               , Span
                               , Type
                               , mainModule
                               , unName
                               )
import Primordial.Typecheck.Kinds ( Kind( KType )
                                  , KindSig
                                  )
import Primordial.Typecheck.Elaborate ( Dict( DictRef )
                                      , Evidence
                                      , Place
                                      , noEvidence
                                      )
import Primordial.Typecheck.Types

-- | A problem found by the type checker, where it was found.
data TypeError = TypeError Span Text
  deriving (Eq, Ord, Show)

-- | What a type name stands for.
data TypeInfo
  = DataType KindSig [Bool]
    -- ^ an algebraic or primitive type; for each parameter, whether the type is
    -- covariant in it (see 'openFor')
  | Synonym KindSig [Name] Type
    -- ^ @type T a b = ...@, expanded wherever it is used
  deriving (Eq, Show)

-- | What the checker knows about a data constructor.
data ConInfo = ConInfo
  { conScheme   :: Scheme
  , conArity    :: Int
  , conFields   :: [Name]   -- ^ in a record, their names
  , conOwner    :: Name     -- ^ the type it belongs to
  , conSiblings :: [Name]   -- ^ all the constructors of that type, in order
  } deriving (Eq, Generic, Show)

data ClassInfo = ClassInfo
  { classKind     :: Kind  -- ^ of what it is about: a type, or a type constructor
  , classSupers   :: [Name]
  , classMethods  :: [(Name, Scheme)]
    -- ^ the first variable is the class's, and the first constraint is that it is in the class
  , classDefaults :: Set Name
  } deriving (Eq, Generic, Show)

-- | @instance Eq a => Eq [a]@: what its dictionary is called, the variables that the type
-- constructor is applied to, and the context.
data InstInfo = InstInfo
  { instName    :: Name
  , instVars    :: [Name]
  , instContext :: [TyPred]
  } deriving (Eq, Generic, Show)

-- | A constraint that a signature or an instance's context promises, on a rigid variable.
data Given = Given Name Ty Dict
  deriving (Eq, Show)

-- | A constraint for which there has to be an instance, with its number (see 'DictRef').
data Wanted = Wanted
  { wantedId :: Int
  , wantedAt :: Span
  , wantedBy :: TyPred
  }

-- | The names in scope.
data Env = Env
  { envValues :: Map Name Scheme
  , envTypes  :: Map Name TypeInfo
  , envCons   :: Map Name ConInfo
  , envModule :: Text       -- ^ the module of the definition that is being checked
  , envClasses   :: Map Name ClassInfo
  , envInstances :: Map (Name, Name) InstInfo  -- ^ by class and type constructor
  , envGivens    :: [Given]
  , envGroup     :: Map Name Int
    -- ^ the bindings of the groups that are being inferred, which are used without passing
    -- dictionaries explicitly ('UseGroup')
  } deriving (Eq, Generic, Show)

emptyEnv :: Env
emptyEnv = Env Map.empty Map.empty Map.empty mainModule Map.empty Map.empty [] Map.empty

data St = St
  { nextId      :: !Int
  , curLevel    :: !Int
  , substs      :: IntMap Ty
  , metaLevels  :: IntMap Int
  , rigidLevels :: IntMap Int
  , found       :: [TypeError]  -- ^ recovered-from errors, latest first
  , pending     :: [Pending]
  , wanted      :: [Wanted]
  , evidenceSt  :: Evidence
  } deriving (Generic)

-- | Fields of a value whose type isn't known yet, so neither is which record it is.
data Pending = Pending
  { pendingAt     :: Span
  , pendingValue  :: Ty            -- ^ the type of the value
  , pendingFields :: [(Name, Ty)]  -- ^ and what those of its fields have to be
  , pendingCons   :: [Name]        -- ^ the constructors in scope that have these fields
  }

-- | Errors abort the binding group they occur in; the group's owner catches
-- them with 'attempt', records them with 'report' and carries on.
type Infer = ReaderT Env (ExceptT TypeError (State St))

-- | Run a computation; also returns the errors that were recovered from, in
-- order, and what was found out for the passes after this one.
runInfer :: Infer a -> (Either TypeError a, [TypeError], Evidence)
runInfer m = (r, reverse (st ^. #found), st ^. #evidenceSt)
  where
    (r, st) = runState (runExceptT (runReaderT m emptyEnv)) St
      { nextId      = 0
      , curLevel    = 0
      , substs      = IntMap.empty
      , metaLevels  = IntMap.empty
      , rigidLevels = IntMap.empty
      , found       = []
      , pending     = []
      , wanted      = []
      , evidenceSt  = noEvidence
      }

-- | The errors recovered from so far, in order.
foundErrors :: Infer [TypeError]
foundErrors = gets (reverse . (^. #found))

-- | Run a computation, turning a failure into a value. The level is restored
-- (it is left incremented when a failure unwinds out of 'inLevel'), and what the
-- computation has postponed is forgotten.
attempt :: Infer a -> Infer (Either TypeError a)
attempt m = do
  lvl <- gets (^. #curLevel)
  ps  <- gets (^. #pending)
  ws  <- gets (^. #wanted)
  r <- (Right <$> m) `catchError` (pure . Left)
  modify' (#curLevel .~ lvl)
  when (isLeft r) $ modify' ((#pending .~ ps) . (#wanted .~ ws))
  pure r

report :: TypeError -> Infer ()
report e = modify' (#found %~ (e :))

-- | A strict 'modify'; the state is updated on every unification.
modify' :: (St -> St) -> Infer ()
modify' f = state (\s -> let s' = f s in s' `seq` ((), s'))

-- * Records

-- | Decide later which record it is.
postpone :: Pending -> Infer ()
postpone p = modify' (#pending %~ (p :))

-- | What has been postponed, in the order that happened. Nothing is, after this.
takePending :: Infer [Pending]
takePending = do
  ps <- gets (^. #pending)
  modify' (#pending .~ [])
  pure (reverse ps)

-- | Add to what later passes need to know.
evidence :: (Evidence -> Evidence) -> Infer ()
evidence f = modify' (#evidenceSt %~ f)

place :: Span -> Infer Place
place sp = asks (\env -> (env ^. #envModule, sp))

-- * Constraints

-- | Something needs an instance; which one is decided when the type is known.
want :: Span -> TyPred -> Infer Dict
want sp p = do
  i <- freshId
  wantAgain (Wanted i sp p)
  pure (DictRef i)

wantAgain :: Wanted -> Infer ()
wantAgain w = modify' (#wanted %~ (w :))

-- | All that is wanted so far, in the order that happened. Nothing is, after this.
takeWanted :: Infer [Wanted]
takeWanted = do
  ws <- gets (^. #wanted)
  modify' (#wanted .~ [])
  pure (reverse ws)

-- * Fresh variables and levels

freshId :: Infer Int
freshId = do
  i <- gets (^. #nextId)
  modify' (#nextId .~ i + 1)
  pure i

-- | A fresh unification variable at the current level.
freshMeta :: Infer Ty
freshMeta = do
  i   <- freshId
  lvl <- gets (^. #curLevel)
  modify' (#metaLevels %~ IntMap.insert i lvl)
  pure (TyMeta i)

freshRigid :: Name -> Infer Ty
freshRigid n = do
  i   <- freshId
  lvl <- gets (^. #curLevel)
  modify' (#rigidLevels %~ IntMap.insert i lvl)
  pure (TyRigid n i)

-- | Run a computation one level deeper.
inLevel :: Infer a -> Infer a
inLevel m = do
  modify' (#curLevel %~ (+ 1))
  r <- m
  modify' (#curLevel %~ subtract 1)
  pure r

metaLevel :: Int -> Infer Int
metaLevel i = gets (IntMap.findWithDefault 0 i . (^. #metaLevels))

-- | The current level, if there is no variable, and otherwise that of the variable. Until
-- that level is left, something can still be found out about it.
levelOf :: Ty -> Infer Int
levelOf = \case
  TyMeta i -> metaLevel i
  _        -> gets (^. #curLevel)

-- | Give the variables of a type at most this level, so that they aren't generalised
-- before it is left.
lowerTo :: Int -> Ty -> Infer ()
lowerTo lvl t = do
  is <- metasOf <$> zonk t
  for_ is $ \i -> modify' (#metaLevels %~ IntMap.adjust (min lvl) i)

-- * Substitution

-- | Follow the substitution at the top of a type only.
resolve :: Ty -> Infer Ty
resolve = \case
  t@(TyMeta i) -> gets (IntMap.lookup i . (^. #substs)) >>= \case
    Just t' -> resolve t'
    Nothing -> pure t
  TyRow ls (Just r) -> tyRow ls . Just <$> resolve r
  t -> pure t

-- | Apply the substitution everywhere in a type.
zonk :: Ty -> Infer Ty
zonk t = resolve t >>= \case
  TyApp f x -> TyApp <$> zonk f <*> zonk x
  t'        -> pure t'

replaceBound :: Map Name Ty -> Ty -> Ty
replaceBound m = \case
  TyBound n -> Map.findWithDefault (TyBound n) n m
  TyApp f x -> TyApp (replaceBound m f) (replaceBound m x)
  TyRow l r -> tyRow l (replaceBound m <$> r)
  t         -> t

replaceMetas :: Map Int Ty -> Ty -> Ty
replaceMetas m = \case
  TyMeta i  -> Map.findWithDefault (TyMeta i) i m
  TyApp f x -> TyApp (replaceMetas m f) (replaceMetas m x)
  TyRow l r -> tyRow l (replaceMetas m <$> r)
  t         -> t

-- * Schemes

-- | A fresh copy of a scheme's type, to use at one place.
instantiate :: Scheme -> Infer ([TyPred], Ty)
instantiate = quantify (const freshMeta)

-- | A scheme's constraints and type, with something in place of the variables.
quantify :: (Name -> Infer Ty) -> Scheme -> Infer ([TyPred], Ty)
quantify f (Forall vs ps t) = do
  m <- Map.fromList . zip vs <$> traverse f vs
  pure ([ TyPred c (replaceBound m p) | TyPred c p <- ps ], replaceBound m t)

-- | The type a binding must be checked against: the scheme's variables
-- become rigid, fit only for themselves.
skolemize :: Scheme -> Infer ([TyPred], Ty)
skolemize = quantify freshRigid

-- | Quantify over the unification variables that are deeper than the current
-- level. Call this after leaving the level the binding was inferred at. Also given the
-- constraints that the type is to have.
generalize :: [TyPred] -> Ty -> Infer Scheme
generalize ps0 t0 = do
  ps  <- for ps0 $ \(TyPred c p) -> TyPred c <$> zonk p
  t   <- zonk t0
  lvl <- gets (^. #curLevel)
  qs  <- filterM (fmap (> lvl) . metaLevel) (metasOf t)
  let names = map (Name . varName) [0 .. length qs - 1]
      bind  = replaceMetas (Map.fromList (zip qs (map TyBound names)))
  pure (Forall names [ TyPred c (bind p) | TyPred c p <- ps ] (bind t))
  where
    varName :: Int -> Text
    varName k = T.singleton (toEnum (fromEnum 'a' + k `mod` 26))
      <> (if k >= 26 then show (k `div` 26) else "")

-- * Rows of effects

-- A computation that has only certain effects can be used where more are allowed.
-- So where a value is passed on, a row without a rest gets a fresh one. That is only
-- sound where the type is covariant, so not in the parameters of functions, for example.
--
-- It is not done to what a @case@ takes apart, nor to rows deep inside a type
-- unless something asks for that. Otherwise the parts of the value would share the
-- fresh variables, and using one of them would add effects to the others.

-- | Open the row of a computation, or of the one that a function returns: the first
-- @{A}@ in @x -> Eff {A} (Stream {A} e a)@.
openRow :: Ty -> Infer Ty
openRow t = zonk t >>= shallow

shallow :: Ty -> Infer Ty
shallow = overCovariant $ \h -> \case
  t@(TyRow _ _)               -> openTail t
  t | h == TyCon (Name "->")  -> shallow t
    | otherwise               -> pure t

-- | Open the rows of a type as far as the expected type has rows in the same places.
openFor :: Ty -> Ty -> Infer Ty
openFor expected actual = do
  e <- zonk expected
  a <- zonk actual
  go True e a
  where
    -- The flag: not inside the argument of a type.
    go outer e a = case (e, a) of
      (_, TyRow _ _)             -> openTail a
      (TyMeta _, _) | outer      -> shallow a
      -- @m a@, where nothing is known about @m@ yet: that will be the computation, with its row.
      (TyApp _ _, _) | outer, (TyMeta _, _) <- unwindApp e -> shallow a
      (TyApp _ _, TyApp _ _)
        | (h, es) <- unwindApp e, (h', as) <- unwindApp a, h == h', length es == length as -> do
            flags <- covariance h
            let outer' = outer && h == TyCon (Name "->")
            opened <- for (zip3 es as (flags <> repeat False)) $ \(e', a', c) ->
              if c then go outer' e' a' else pure a'
            pure (foldl' TyApp h opened)
      _                          -> pure a

openTail :: Ty -> Infer Ty
openTail = \case
  TyRow ls Nothing -> tyRow ls . Just <$> freshMeta
  t                -> pure t

-- | Change the arguments that a type is covariant in; the function is also given
-- the type constructor.
overCovariant :: (Ty -> Ty -> Infer Ty) -> Ty -> Infer Ty
overCovariant f t = case unwindApp t of
  (_, [])   -> pure t
  (h, args) -> do
    flags <- covariance h
    foldl' TyApp h <$> for (zip args (flags <> repeat False)) (\(a, c) -> if c then f h a else pure a)

-- | Whether a type constructor is covariant, for each argument.
covariance :: Ty -> Infer [Bool]
covariance = \case
  TyCon (Name "->") -> pure [False, True]
  TyCon (Name n) | "(" `T.isPrefixOf` n -> pure (repeat True)
  TyCon n -> asks (Map.lookup n . (^. #envTypes)) <&> \case
    Just (DataType _ flags) -> flags
    _                       -> []
  _ -> pure []

-- * Unification

-- | @unify span expected actual@ makes the two types equal, or fails with an
-- error at the span.
unify :: Span -> Ty -> Ty -> Infer ()
unify sp expected actual = go expected actual
  where
    go a b = do
      a' <- resolve a
      b' <- resolve b
      case (a', b') of
        (TyMeta i, TyMeta j) | i == j       -> pass
        (TyMeta i, t)                       -> bindOrGrow i t
        (t, TyMeta i)                       -> bindOrGrow i t
        (TyRow ls r, TyRow ms s)            -> rows (ls, r) (ms, s)
        (TyRow ls r, TyRigid _ _)           -> rows (ls, r) (Set.empty, Just b')
        (TyRigid _ _, TyRow ms s)           -> rows (Set.empty, Just a') (ms, s)
        (TyCon x, TyCon y) | x == y         -> pass
        (TyRigid _ i, TyRigid _ j) | i == j -> pass
        (TyApp f x, TyApp g y)              -> do
          takesType f g
          takesType g f
          go f g
          go x y
        _                                   -> failWith "type mismatch"
    -- A variable only stands for constructors that take types. So @f a@ is @Eff r x@ with a
    -- type for @a@, but @f a b@ isn't, as @a@ would be a row.
    takesType var con = (,) <$> spineOf 0 var <*> spineOf 0 con >>= \case
      ((TyCon _, _), _)       -> pass
      (_, (TyCon n, applied)) -> do
        info <- asks (Map.lookup n . (^. #envTypes))
        case info of
          Just (DataType sig _) | k : _ <- drop applied (sig ^. #params), k /= KType -> failWith "type mismatch"
          _ -> pass
      _                       -> pass
    spineOf :: Int -> Ty -> Infer (Ty, Int)
    spineOf n t = resolve t >>= \case
      TyApp f _ -> spineOf (n + 1) f
      t'        -> pure (t', n)
    -- Rows are equal if they have the same effects, so what only one has must be
    -- in the rest of the other.
    rows (ls, r) (ms, s) = do
      let (onlyL, onlyM) = (Set.difference ls ms, Set.difference ms ls)
      case (Set.null onlyL, Set.null onlyM) of
        (True, True)   -> case (r, s) of
          (Nothing, Nothing) -> pass
          (Just x, Just y)   -> go x y
          -- Only a variable that isn't rigid can be the empty row.
          (Just _, Nothing)  -> grow Set.empty r Nothing
          (Nothing, Just _)  -> grow Set.empty s Nothing
        (True, False)  -> grow onlyM r s
        (False, True)  -> grow onlyL s r
        (False, False)
          | r == s     -> freshMeta >>= grow (Set.union onlyL onlyM) r . Just
          | otherwise  -> do
              more <- freshMeta
              grow onlyM r (Just more)
              grow onlyL s (Just more)
    grow missing rest more = case rest of
      Just (TyMeta i) -> bindOrGrow i (tyRow missing more)
      _               -> failWith (notAllowed (Set.toList missing))
    notAllowed ls = case ls of
      []  -> "type mismatch"
      [l] -> "the effect " <> unName l <> " is not allowed here"
      _   -> "the effects " <> T.intercalate ", " (map unName ls) <> " are not allowed here"
    -- r = {A | r} holds for every row with an A.
    bindOrGrow i = \case
      TyRow ls (Just (TyMeta j)) | i == j -> freshMeta >>= bindMeta i . tyRow ls . Just
      t                                   -> bindMeta i t
    bindMeta i t = do
      t'  <- zonk t
      lvl <- metaLevel i
      occursAndLevels i lvl t'
      modify' (#substs %~ IntMap.insert i t')
    occursAndLevels i lvl = \case
      TyMeta j
        | j == i    -> failWith "occurs check: this would make an infinite type"
        | otherwise -> do
            lj <- metaLevel j
            when (lj > lvl) $ modify' (#metaLevels %~ IntMap.insert j lvl)
      TyRigid n r -> do
        lr <- gets (IntMap.findWithDefault 0 r . (^. #rigidLevels))
        when (lr > lvl) $
          failWith ("the type variable '" <> unName n
            <> "' would escape its scope (it is rigid: it comes from a type signature)")
      TyApp f x   -> occursAndLevels i lvl f >> occursAndLevels i lvl x
      TyRow _ r   -> traverse_ (occursAndLevels i lvl) r
      _           -> pass
    failWith why = do
      e <- zonk expected
      a <- zonk actual
      let (es, as) = case renderTys [e, a] of
            [x, y] -> (x, y)
            _      -> ("?", "?")
      throwError . TypeError sp $
        why <> "\n  expected: " <> es <> "\n  actual:   " <> as
