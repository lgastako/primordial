{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE MultiWayIf        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedLabels  #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections     #-}

-- | Hindley-Milner inference over a fixity-resolved module.
--
-- Bindings are inferred a block at a time, in the order given by
-- 'Primordial.Syntax.Deps.bindingGroups', and generalised group by group
-- (let-polymorphism). A binding with a type signature is checked against it
-- instead: its signature is in scope from the start of the block, which is
-- what allows polymorphic recursion and mutual recursion through signed
-- bindings.
--
-- A type error aborts the binding group it occurs in. The group's names are
-- then given a type that fits anywhere, so that one mistake doesn't bury the
-- rest of the program in follow-on errors.
module Primordial.Typecheck.Infer
  ( inferModule
  ) where

import Primordial.Prelude hiding ( TypeError )

import Control.Lens ( (%~)
                    , (.~)
                    , (^.)
                    )

import Data.List ( zip3 )

import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set
import qualified Data.Text       as T

import Primordial.Syntax.AST
import Primordial.Syntax.Builtins ( builtinDataDecls
                                  , builtinPrimTypes
                                  , builtinSigs
                                  , builtinValue
                                  )
import Primordial.Syntax.Deps     ( BindGroup( BindGroup )
                                  , bindingGroups
                                  , components
                                  )
import Primordial.Typecheck.Kinds ( Kind( KFun, KRow, KType )
                                  , KindSig( KindSig )
                                  , inferClassKinds
                                  , inferKinds
                                  , spine
                                  , varKinds
                                  )
import Primordial.Typecheck.Monad
import Primordial.Typecheck.Deriving  ( derivable
                                      , derivedMethods
                                      )
import Primordial.Typecheck.Elaborate ( Dict(..)
                                      , DictType( DictType )
                                      , Record( Record )
                                      , Use(..)
                                      , bindName
                                      , moduleOf
                                      , superName
                                      )
import Primordial.Typecheck.Types

-- | Infer the top-level bindings of a module. Errors that were recovered from
-- are recorded in the monad ('report'); the types of the bindings that
-- failed are not meaningful.
inferModule :: Module -> Infer (Map Name Scheme)
inferModule (Module _ _ ds) = do
  env0 <- builtinEnv
  env1 <- extendDecls env0 ds
  env2 <- local (const env1) (withClasses ds)
  (env3, is) <- local (const env2) (withInstances ds)
  local (const env3) $ do
    types <- inferBlock ds
    local (extendValues types) $ do
      for_ [ d | d@DClass{} <- ds ] checkDefaults
      traverse_ checkInstance is
    -- The types of bindings that weren't generalised can depend on all of the module.
    _ <- recording (settle False)
    let methodTypes = Map.fromList (concatMap (^. #classMethods) (Map.elems (env3 ^. #envClasses)))
    for (Map.union types methodTypes) $ \(Forall vs ps t) -> Forall vs ps <$> zonk t

-- | The environment of the built-in types, constructors and values.
builtinEnv :: Infer Env
builtinEnv = do
  let prims = emptyEnv & #envTypes .~ Map.fromList [ (n, DataType (KindSig [] KType) []) | n <- builtinPrimTypes ]
  env <- extendDecls prims builtinDataDecls
  local (const env) $ do
    vals <- for builtinSigs $ \(n, t) -> (,) n <$> schemeOfType t
    let resolved = [ (builtinValue n, s) | (n, s) <- vals ]
    pure (env & #envValues %~ Map.union (Map.fromList (vals <> resolved)))

-- * Types and constructors

-- | Add the type and data declarations of a module to an environment. Errors
-- in them are reported and the declaration is skipped, or, for a
-- constructor, given a type that fits anywhere.
extendDecls :: Env -> [Decl] -> Infer Env
extendDecls env ds = do
  let env1 = env & #envTypes %~ Map.union (Map.fromList
        [ (n, DataType (kindSig n ps) (covariant n ps)) | DData _ n ps _ _ <- ds ]
        <> Map.fromList [ (n, Synonym (kindSig n ps) (map paramName ps) t) | DType _ n ps t <- ds ])
  cons <- local (const env1) $ do
    traverse_ checkSynonym ds
    concat <$> traverse dataCons ds
  pure (env1 & #envCons %~ Map.union (Map.fromList cons))
  where
    variances = covariance (env ^. #envTypes) ds
    covariant n ps = Map.findWithDefault (map (const False) ps) n variances
    kinds = inferKinds (Map.map kindsOf (env ^. #envTypes)) ds
    kindSig n ps = Map.findWithDefault (KindSig (map (const KType) ps) KType) n kinds
    checkSynonym = \case
      DType _ n ps t -> void . recording $ do
        vars <- declVars n ps
        toTyOfAnyKind vars t
      _              -> pass

-- | For the types that are declared, whether each is covariant in each of its
-- parameters: these occur only as values it holds or produces, never as ones
-- it takes. It is the greatest solution, as the types can be recursive.
covariance :: Map Name TypeInfo -> [Decl] -> Map Name [Bool]
covariance known ds = go (Map.fromList [ (n, map (const True) vs) | (n, vs, _) <- types' ])
  where
    types' = [ (n, map paramName vs, concat [ ts | ConDecl _ _ _ ts <- cons ]) | DData _ n vs cons _ <- ds ]
          <> [ (n, map paramName vs, [t]) | DType _ n vs t <- ds ]
    go acc
      | acc' == acc = acc
      | otherwise   = go acc'
      where
        acc' = Map.fromList
          [ (n, [ v `Set.notMember` taken | v <- vs ])
          | (n, vs, ts) <- types'
          , let taken = Set.fromList (concatMap (negative False) ts)
          ]
        -- The variables that occur where values are taken; the flag says
        -- whether the type itself is in such a place.
        negative :: Bool -> Type -> [Name]
        negative neg = \case
          TVar _ v    -> [ v | neg ]
          TCon _ _    -> []
          TFun _ a b  -> negative (not neg) a <> negative neg b
          TTuple _ ts -> concatMap (negative neg) ts
          TList _ t   -> negative neg t
          TRow _ _ r  -> foldMap (negative neg) r
          TQual _ _ t -> negative neg t
          t@TApp{}    -> let (h, args) = spine t in negative neg h <> concat
            [ if c then negative neg a else typeVars a | (a, c) <- zip args (params h <> repeat False) ]
        params = \case
          TCon _ n -> case (Map.lookup n acc, Map.lookup n known) of
            (Just flags, _)                    -> flags
            (Nothing, Just (DataType _ flags)) -> flags
            _                                  -> []
          _ -> []

dataCons :: Decl -> Infer [(Name, ConInfo)]
dataCons = \case
  DData _ owner ps cds _ -> declVars owner ps >>= \vars -> for cds $ \(ConDecl _ c names fields) -> do
    let vs       = map paramName ps
        siblings = [ n | ConDecl _ n _ _ <- cds ]
        result   = foldl' TyApp (TyCon owner) (map TyBound vs)
    scheme <- recording (traverse (toTy vars) fields) <&> \case
      Just tys -> Forall vs [] (foldr tyFun result tys)
      Nothing  -> poison
    pure (c, ConInfo scheme (length fields) names owner siblings)
  _ -> pure []

-- | The type variables in scope, with their kinds.
type TypeVars = Map Name (Kind, Ty)

boundVars :: [(Name, Kind)] -> TypeVars
boundVars vs = Map.fromList [ (v, (k, TyBound v)) | (v, k) <- vs ]

-- | The parameters of a type that is declared.
declVars :: Name -> [TypeParam] -> Infer TypeVars
declVars n ps = asks (Map.lookup n . (^. #envTypes)) <&> \info ->
  boundVars (zip (map paramName ps) (foldMap ((^. #params) . kindsOf) info <> repeat KType))

kindsOf :: TypeInfo -> KindSig
kindsOf = \case
  DataType sig _  -> sig
  Synonym sig _ _ -> sig

-- | Convert a surface type to a 'Ty'. Type constructors must be applied to as many
-- arguments as they take, each of the right kind, and synonyms are expanded. A row
-- of effects, or a constructor that lacks arguments, can only be an argument, or what a
-- synonym stands for.
toTy :: TypeVars -> Type -> Infer Ty
toTy vars t = convert 64 vars t >>= needType t

toTyOfAnyKind :: TypeVars -> Type -> Infer Ty
toTyOfAnyKind vars t = snd <$> convert 64 vars t

-- | Convert a type of any kind, and say which it has. The number limits how deep synonyms
-- are expanded.
convert :: Int -> TypeVars -> Type -> Infer (Kind, Ty)
convert fuel vars = \case
  TVar sp n -> case Map.lookup n vars of
    Just t  -> pure t
    Nothing -> throwError (TypeError sp ("type variable not in scope: '" <> unName n <> "'"))
  TFun _ a b      -> (,) KType <$> (tyFun <$> type' a <*> type' b)
  TList _ a       -> (,) KType . tyList <$> type' a
  TTuple _ ts     -> (,) KType . tyTuple <$> traverse type' ts
  TRow _ ls rest  -> do
    traverse_ checkLabel ls
    -- Being the rest of a row makes a variable a row, so its kind is right.
    (,) KRow . tyRow (Set.fromList [ n | TCon _ n <- ls ]) <$> traverse (map snd . convert fuel vars) rest
  TQual sp _ _    -> throwError (TypeError sp "constraints can only come before the whole type of a signature")
  t               -> case spine t of
    (TCon sp n, args) -> asks (Map.lookup n . (^. #envTypes)) >>= \case
      Nothing   -> do
        isClass <- asks (Map.member n . (^. #envClasses))
        throwError . TypeError sp $ if isClass
          then "'" <> unName n <> "' is a class, not a type; a constraint comes before the type, as in " <> unName n <> " a => a -> a"
          else "type not in scope: '" <> unName n <> "'"
      Just info -> do
        let KindSig ks kind = kindsOf info
            arity           = length ks + arityOf kind
        when (length args > arity) $ throwError (arityError sp n arity (length args))
        case info of
          DataType _ _ -> do
            args' <- for (zip ks args) $ \(k, a) -> argument n k a
            pure (foldr KFun kind (drop (length args) ks), foldl' TyApp (TyCon n) args')
          Synonym _ ps body
            | fuel <= 0               -> throwError (TypeError sp ("type synonym '" <> unName n <> "' expands forever"))
            | length args < length ks -> throwError (arityError sp n arity (length args))
            | otherwise               -> do
                args' <- for (zip ks args) $ \(k, a) -> argument n k a
                (k', body') <- convert (fuel - 1) (Map.fromList (zip ps (zip ks args'))) body
                -- It can stand for a constructor, which takes the other arguments.
                foldM (\(k, f) a -> case k of
                  KFun ka kr -> (,) kr . TyApp f <$> argument n ka a
                  _          -> throwError (arityError sp n arity (length args))) (k', body') (drop (length ks) args)
    -- A variable can stand for a type constructor, but only for one that takes types.
    -- 'unify' relies on that.
    (h, args)         -> do
      (k, h') <- convert fuel vars h
      foldM (\(kf, f) a -> case kf of
        KFun _ kr -> (,) kr . TyApp f <$> type' a
        _         -> throwError . TypeError (typeSpan h) $
          named h <> " is used as a type elsewhere, or with fewer arguments, so it can't be applied here") (k, h') args
  where
    type' :: Type -> Infer Ty
    type' t = convert fuel vars t >>= needType t

    argument :: Name -> Kind -> Type -> Infer Ty
    argument n wantedKind a = convert fuel vars a >>= \(k, t) -> case (wantedKind, k) of
      _ | wantedKind == k -> pure t
      (KType, KRow)
        | TVar _ _ <- a -> throwError (misplacedRow a)
        | otherwise     -> throwError . TypeError (typeSpan a) $
            "'" <> unName n <> "' takes a type here, not a row of effects" <> marking n
      (KType, _)        -> needType a (k, t)
      (KRow, _)         -> throwError . TypeError (typeSpan a) $
        "'" <> unName n <> "' takes a row of effects here, not a type" <> asRow a
      _                 -> throwError . TypeError (typeSpan a) $
        "'" <> unName n <> "' takes a type constructor with " <> count (arityOf wantedKind) <> " here"

    -- The program's own types may only need a mark.
    marking n = case n of
      Global m _ | m `elem` compilerModules -> ""
      _ -> "\n(if this parameter is meant for a row, mark it where the type is declared: data " <> unName n <> " {r} = ...)"
    asRow = \case
      TCon _ n | n `notElem` builtinPrimTypes -> "; did you mean {" <> unName n <> "}?"
      _                                       -> ", as in {Console}"

    checkLabel = \case
      TCon sp n -> asks (Map.lookup n . (^. #envTypes)) >>= \case
        Just (DataType (KindSig [] _) _) -> pass
        _ -> throwError (TypeError sp ("'" <> unName n <> "' can't be an effect: that has to be a data type without parameters"))
      t -> throwError (TypeError (typeSpan t) "an effect has to be a type's name")

arityOf :: Kind -> Int
arityOf = \case
  KFun _ k -> 1 + arityOf k
  _        -> 0

arityError :: Span -> Name -> Int -> Int -> TypeError
arityError sp n wantedCount have = TypeError sp $
  "type '" <> unName n <> "' takes " <> count wantedCount <> ", but is given " <> show have

count :: Int -> Text
count k = show k <> (if k == 1 then " argument" else " arguments")

-- | A type in words, for messages about its kind.
named :: Type -> Text
named t = case fst (spine t) of
  TVar _ v -> "'" <> unName v <> "'"
  TCon _ n -> "'" <> unName n <> "'"
  _        -> "this"

-- | What something is converted to where there has to be a type.
needType :: Type -> (Kind, Ty) -> Infer Ty
needType t (k, t') = case (k, spine t) of
  (KType, _)                -> pure t'
  (KFun _ _, (TCon sp n, args)) -> throwError (arityError sp n (length args + arityOf k) (length args))
  (KFun _ _, _)             -> throwError . TypeError (typeSpan t) $
    named t <> " is a type constructor elsewhere, which lacks " <> count (arityOf k) <> " here"
  _                         -> throwError (misplacedRow t)

-- | A row where there has to be a type.
misplacedRow :: Type -> TypeError
misplacedRow t = TypeError (typeSpan t) $ case spine t of
  (TVar _ v, _) -> "'" <> unName v <> "' can't be a type here, because it is a row of effects elsewhere"
  (TCon _ n, _) -> "'" <> unName n <> "' is a row of effects, which can only be the argument of a type, as in Eff "
    <> unName n <> " ()"
  _             -> "a row of effects can only be the argument of a type, as in Eff {Console} ()"

-- | The scheme of a type written in a signature or annotation: its type
-- variables are all quantified. Where they are says what kind they have.
schemeOfType :: Type -> Infer Scheme
schemeOfType = schemeWith []

-- | The same, with some variables that come first, whether they occur or not.
schemeWith :: [(Name, Kind)] -> Type -> Infer Scheme
schemeWith first' whole = do
  (vars, body) <- typeWithVars (Map.fromList first') KType whole
  ps <- traverse (constraint vars) ctx
  pure (Forall (ordNub (map fst first' <> typeVars whole)) ps body)
  where
    ctx = case whole of
      TQual _ ps _ -> ps
      _            -> []

-- | Convert a type of this kind, with all of its variables in scope. Where they are says what
-- kind they have, unless that is given.
typeWithVars :: Map Name Kind -> Kind -> Type -> Infer (TypeVars, Ty)
typeWithVars given want' whole = do
  sigs  <- asks (Map.map kindsOf . (^. #envTypes))
  kinds <- asks (Map.map (^. #classKind) . (^. #envClasses))
  let vars = boundVars (Map.toList (varKinds sigs kinds given want' whole))
  (k, t') <- convert 64 vars t
  if | k == want'     -> pure (vars, t')
     | want' == KType -> (,) vars <$> needType t (k, t')
     | otherwise      -> throwError . TypeError (typeSpan t) $
         "this has to be a type constructor that lacks " <> count (arityOf want')
           <> case spine t of
                (TCon _ n, args) | arityOf k + length args > arityOf want' ->
                  ", as in " <> T.unwords (unName n : take (arityOf k + length args - arityOf want') (map (T.singleton . toEnum) [97 ..]))
                _ -> ""
  where
    t = case whole of
      TQual _ _ b -> b
      _           -> whole

constraint :: TypeVars -> Pred -> Infer TyPred
constraint vars (Pred sp c t) = do
  info <- lookupClass sp c
  case t of
    TVar _ v -> case Map.lookup v vars of
      Just (k, t')
        | k == info ^. #classKind -> pure (TyPred c t')
        | otherwise -> throwError . TypeError sp $ case info ^. #classKind of
            KType -> "'" <> unName c <> "' is a class of types, but '" <> unName v <> "' is "
              <> (if k == KRow then "a row of effects" else "a type constructor") <> " here"
            k'    -> "'" <> unName c <> "' is a class of type constructors with " <> count (arityOf k')
              <> ", but '" <> unName v <> "' is something else here"
      Nothing -> throwError (TypeError sp ("the constraint is about '" <> unName v <> "', which the type doesn't mention"))
    _ -> throwError (TypeError sp "a constraint has to be about a type variable")

lookupClass :: Span -> Name -> Infer ClassInfo
lookupClass sp c = asks (Map.lookup c . (^. #envClasses)) >>= \case
  Just info -> pure info
  Nothing   -> throwError (TypeError sp ("'" <> unName c <> "' is not a class"))

-- | Run a computation, recording its error if it has one.
recording :: Infer a -> Infer (Maybe a)
recording m = attempt m >>= \case
  Right a -> pure (Just a)
  Left e  -> report e >> pure Nothing

-- | The type of a name whose definition failed to check: it fits anywhere.
poison :: Scheme
poison = Forall [Name "a"] [] (TyBound (Name "a"))

-- * Blocks of bindings

-- | Infer the bindings of a block (a module, @let@ or @where@), returning the
-- scheme of each name it binds.
inferBlock :: [Decl] -> Infer (Map Name Scheme)
inferBlock ds = do
  sigs <- fmap (Map.fromList . catMaybes) . for signed $ \(n, t) ->
    fmap ((,) n) <$> recording (schemeOfType t)
  let step acc grp = do
        new <- local (extendValues acc) (inferGroup sigs grp)
        pure (Map.union new acc)
  foldM step sigs (bindingGroups ds)
  where
    defined = [ n | DFun _ n _ <- ds ]
    signed  = [ (n, t) | DSig _ ns t <- ds, n <- ns, n `elem` defined ]

inferGroup :: Map Name Scheme -> BindGroup -> Infer (Map Name Scheme)
inferGroup sigs (BindGroup members _) = inModule $ case members of
  [DFun sp n clauses] | Just sch <- Map.lookup n sigs -> do
    _ <- recording (checkSigned sp sch clauses)
    pure (Map.singleton n sch)
  _ -> do
    let fs = [ (sp, n, cs') | DFun sp n cs' <- members ]
    r <- recording (inferUnsigned fs)
    pure . Map.fromList $ case r of
      Just schemes -> schemes
      Nothing      -> [ (n, poison) | (_, n, _) <- fs ]
  where
    -- Only top-level definitions say what module they are in.
    inModule = case members of
      DFun _ n@Global{} _ : _ -> local (#envModule .~ moduleOf n)
      _                       -> identity

-- | Check a binding against its signature.
checkSigned :: Span -> Scheme -> [Clause] -> Infer ()
checkSigned sp sch clauses = checkAgainst sp sch $ \expected -> do
  actual <- inferClauses (Just expected) clauses >>= openFor expected
  unify sp expected actual

-- | Check something against a scheme, given what does that for its type. What is at the
-- span takes the dictionaries for the scheme's constraints as parameters.
checkAgainst :: Span -> Scheme -> (Ty -> Infer ()) -> Infer ()
checkAgainst sp sch check' = inLevel $ do
  (ps, expected) <- skolemize sch
  withGivens sp ps (check' expected <* settle False)

-- | With parameters for some constraints on rigid variables, which are returned.
withGivens :: Span -> [TyPred] -> Infer a -> Infer a
withGivens sp ps m = do
  names <- traverse (const dictParam) ps
  at    <- place sp
  unless (null names) . evidence $ #abstracts %~ Map.insert at names
  gs    <- concat <$> for (zip names ps) (\(n, TyPred c t) -> withSupers c t (DictParam n))
  local (#envGivens %~ (gs <>)) m

dictParam :: Infer Name
dictParam = Name . ("dictionary " <>) . show <$> freshId

-- | What a dictionary gives: its own class and all the superclasses.
withSupers :: Name -> Ty -> Dict -> Infer [Given]
withSupers c t d = do
  supers <- asks (maybe [] (^. #classSupers) . Map.lookup c . (^. #envClasses))
  (Given c t d :) . concat <$> for supers (\s -> withSupers s t (DictSuper (superName c s) d))

-- | Infer a group of mutually recursive bindings that have no signatures,
-- and generalise them together. They all get the same constraints.
inferUnsigned :: [(Span, Name, [Clause])] -> Infer [(Name, Scheme)]
inferUnsigned fs = do
  gid <- freshId
  (tys, open) <- settling True $ do
    metas <- traverse (const freshMeta) fs
    let mono = Map.fromList (zip names (map monoScheme metas))
    local ((#envGroup %~ Map.union (Map.fromList (map (, gid) names))) . extendValues mono) $
      for_ (zip fs metas) $ \((sp, _, clauses), m) -> do
        t <- inferClauses Nothing clauses
        unify sp m t
    pure metas
  if any (\(_, _, clauses) -> or [ null ps | Clause _ ps _ <- clauses ]) fs
    -- A value is computed once, so it can't depend on dictionaries. What is wanted for it
    -- has to be found with the type that its uses give it.
    then do
      lvl <- gets (^. #curLevel)
      for_ open $ \w -> case wantedBy w of
        TyPred _ t -> lowerTo lvl t >> wantAgain w
      schemes <- traverse (generalize []) tys
      pure (zip names schemes)
    else do
      kept <- abstractOver open
      evidence $ #groups %~ IntMap.insert gid (map fst kept)
      for_ fs $ \(sp, _, _) -> do
        at <- place sp
        unless (null kept) . evidence $ #abstracts %~ Map.insert at (map fst kept)
      schemes <- for tys $ \t -> do
        t' <- zonk t
        for_ open $ \w -> case wantedBy w of
          TyPred c p -> do
            p' <- zonk p
            unless (all (`elem` metasOf t') (metasOf p')) $ throwError (undetermined w c)
        generalize (map snd kept) t'
      pure (zip names schemes)
  where
    names = [ n | (_, n, _) <- fs ]

-- | Make parameters for constraints on variables that are about to be generalised: one for
-- each class and variable, and none for the superclasses of another.
abstractOver :: [Wanted] -> Infer [(Name, TyPred)]
abstractOver open = do
  ws <- for open $ \w -> case wantedBy w of
    TyPred c t -> (,) w . TyPred c <$> zonk t
  let distinct = ordNubOn' (map snd ws)
  implied <- fmap concat . for distinct $ \p@(TyPred c t) -> do
    gs <- withSupers c t (DictRef 0)
    pure [ TyPred c' t' | Given c' t' _ <- gs, TyPred c' t' /= p ]
  let kept = filter (`notElem` implied) distinct
  names <- traverse (const dictParam) kept
  gs <- concat <$> for (zip names kept) (\(n, TyPred c t) -> withSupers c t (DictParam n))
  for_ ws $ \(w, TyPred c t) ->
    for_ (head [ d | Given c' t' d <- gs, c' == c, t' == t ]) $ \d ->
      evidence $ #found %~ IntMap.insert (wantedId w) d
  pure (zip names kept)
  where
    ordNubOn' = foldr (\p ps -> p : filter (/= p) ps) []

extendValues :: Map Name Scheme -> Env -> Env
extendValues m = (#envValues %~ Map.union m) . (#envGroup %~ (`Map.withoutKeys` Map.keysSet m))

-- | The type of a function from its equations, which must all agree. If the type
-- it should have is known, so are the types of the patterns before the
-- bodies are looked at. What they bind then has exactly the effects of the
-- signature, and can be opened ('openFor').
inferClauses :: Maybe Ty -> [Clause] -> Infer Ty
inferClauses expected clauses = do
  tys <- for clauses $ \(Clause sp ps rhs) -> do
    (pts, binds) <- inferPats ps
    result <- for expected $ expectParams (zip ps pts)
    rt <- local (extendValues (monoBinds binds)) (inferRhs result rhs)
    pure (sp, foldr tyFun rt pts)
  case tys of
    []                -> freshMeta
    (_, t) : rest -> do
      for_ rest $ \(sp, t') -> unify sp t t'
      pure t

-- | Give patterns the types of the parameters of the expected type, as far as
-- it is known to be a function, and return what is expected of the result.
expectParams :: [(Pat, Ty)] -> Ty -> Infer Ty
expectParams pts t = case pts of
  []              -> pure t
  (p, pt) : rest  -> resolve t >>= \t' -> case unwindApp t' of
    (TyCon (Name "->"), [a, b]) -> unify (patSpan p) a pt >> expectParams rest b
    -- Too many parameters is an error that is reported when the whole is compared.
    _                           -> freshMeta

monoBinds :: [(Name, Ty)] -> Map Name Scheme
monoBinds binds = Map.fromList [ (n, monoScheme t) | (n, t) <- binds ]

-- | The right-hand side of an equation or case alternative: where-bindings
-- over guards or a plain body.
inferRhs :: Maybe Ty -> Rhs -> Infer Ty
inferRhs expected (Rhs _ body ws) = do
  schemes <- inferBlock ws
  local (extendValues schemes) $ case body of
    Unguarded e -> inferOpen expected e
    Guarded gs  -> do
      result <- freshMeta
      for_ gs $ \(Guard _ c e) -> do
        tc <- infer c
        unify (exprSpan c) tyBool tc
        te <- inferOpen expected e
        unify (exprSpan e) result te
      pure result

-- * Expressions

-- | The type of an expression whose value is passed on, so that it can be used
-- where more effects are allowed than it has.
inferOpen :: Maybe Ty -> Expr -> Infer Ty
inferOpen expected e = inferFor expected e >>= openRow

-- | Infer a type, given the one that is expected, if that is known. It is only a
-- hint, for the parameters of a lambda: the caller still has to compare the types.
-- Knowing what a parameter's effects are before looking at the body is what
-- keeps them apart from the body's own (see 'openFor').
inferFor :: Maybe Ty -> Expr -> Infer Ty
inferFor expected = \case
  ELam _ ps b -> do
    (pts, binds) <- inferPats ps
    result <- for expected $ expectParams (zip ps pts)
    tb <- local (extendValues (monoBinds binds)) (inferOpen result b)
    pure (foldr tyFun tb pts)
  ELet _ ds b -> do
    schemes <- inferBlock ds
    local (extendValues schemes) (inferFor expected b)
  EIf _ c t e -> do
    tc <- infer c
    unify (exprSpan c) tyBool tc
    tt <- inferOpen expected t
    te <- inferOpen expected e
    unify (exprSpan e) tt te
    pure tt
  ECase _ scrutinee alts -> do
    ts     <- infer scrutinee
    result <- freshMeta
    for_ alts $ \(CaseAlt _ p rhs@(Rhs rsp _ _)) -> do
      (tp, binds) <- inferPat p
      unify (patSpan p) ts tp
      tr <- local (extendValues (monoBinds binds)) (inferRhs expected rhs)
      unify rsp result tr
    pure result
  EDo sp stmts -> inferDo expected sp stmts
  e -> infer e

-- | The type of a @do@ block. All of its statements are in the same monad, @m@, which has the
-- effects of all of them. If the type that the block should have is known, so is @m@, and
-- a statement that doesn't fit is reported by itself. Only the last statement and those with a
-- @<-@ can have a result other than @()@.
inferDo :: Maybe Ty -> Span -> [Stmt] -> Infer Ty
inferDo expected sp stmts
  | null [ () | SBind{} <- stmts ], length [ () | SExpr{} <- stmts ] == 1 = do
      -- There is nothing to sequence, so this can be of any type.
      let only = \case
            SLet _ ds : rest -> inferBlock ds >>= \schemes -> local (extendValues schemes) (only rest)
            SExpr _ e : _    -> inferFor expected e
            _                -> freshMeta
      only stmts
  | otherwise = do
      t <- valueType sp bindName >>= zonk
      m <- case unwindApp t of
        (TyCon (Name "->"), TyApp m _ : _) -> pure m
        _                                  -> throwError (TypeError sp "internal error: the type of >>=")
      for_ expected $ zonk >=> \case
        TyApp m' _ -> unify sp m' m
        _          -> pass
      go m stmts
  where
    go m = \case
      [SExpr _ e]        -> statement m e (Just expected)
      SExpr _ e : rest   -> do
        a <- statement m e Nothing >>= resultOf
        nothingLost (exprSpan e) a
        go m rest
      SBind _ p e : rest -> do
        a <- statement m e Nothing >>= resultOf
        (tp, binds) <- inferPat p
        unify (patSpan p) a tp
        local (extendValues (monoBinds binds)) (go m rest)
      SLet _ ds : rest   -> inferBlock ds >>= \schemes -> local (extendValues schemes) (go m rest)
      []                 -> freshMeta
    resultOf = zonk >=> \case
      TyApp _ a -> pure a
      _         -> freshMeta
    -- A result that nobody looks at may be an error, so dropping one has to be written down.
    nothingLost s a
      | a == unit = pass
      | otherwise = case a of
          TyMeta _ -> unify s unit a
          _        -> throwError . TypeError s $
            "this statement throws away its result, of the type " <> T.concat (renderTys [a])
              <> "\n(write '_ <- ' in front of it if you don't need that)"
    unit = tyTuple []
    statement m e hint = do
      want' <- TyApp m <$> freshMeta
      te    <- inferFor (join hint <|> Just want') e >>= openFor want'
      unify (exprSpan e) want' te
      pure want'

infer :: Expr -> Infer Ty
infer = \case
  EVar sp n -> valueType sp n
  ECon sp n -> conType sp n
  ELit _ l  -> pure (litType l)
  EApp _ f x -> do
    tf <- infer f
    applyTo (exprSpan f) tf x
  ERecord sp _ _ -> throwError (TypeError sp "internal error: unresolved record")
  ELamCase sp _ -> throwError (TypeError sp "internal error: unresolved \\case")
  EField sp e f cons -> do
    te <- infer e
    ts <- fieldTypes sp te [f] cons
    maybe freshMeta pure (head ts)
  EUpdate sp e fs cons -> do
    te <- infer e
    ts <- fieldTypes sp te [ f | Field _ f _ <- fs ] cons
    for_ (zip ts fs) $ \(t, Field _ _ x) -> do
      tx <- inferFor (Just t) x >>= openFor t
      unify (exprSpan x) t tx
    pure te
  e@ELam{} -> inferFor Nothing e
  e@ELet{}  -> inferFor Nothing e
  e@EIf{}   -> inferFor Nothing e
  e@ECase{} -> inferFor Nothing e
  e@EDo{}   -> inferFor Nothing e
  ETuple _ es -> tyTuple <$> traverse (inferOpen Nothing) es
  EList _ es -> do
    element <- freshMeta
    for_ es $ \e -> inferOpen Nothing e >>= unify (exprSpan e) element
    pure (tyList element)
  EAnn sp e t -> do
    sch <- schemeOfType t
    checkAgainst sp sch $ \expected -> do
      actual <- inferFor (Just expected) e >>= openFor expected
      unify (exprSpan e) expected actual
    instantiateAt sp sch
  ENeg _ e -> do
    te <- infer e
    unify (exprSpan e) tyInt te
    pure tyInt
  EOp sp n l r -> do
    tf <- if isConName n then conType sp n else valueType sp n
    applyTo sp tf l >>= \tf' -> applyTo sp tf' r
  EOpSeq sp _ -> throwError (TypeError sp "internal error: unresolved operator sequence")

-- | The result of applying a function (of the given type, at the given span)
-- to an argument. When the function's type is already known to be a function
-- type, the argument is checked against its parameter, so that a mismatch is
-- reported at the argument.
applyTo :: Span -> Ty -> Expr -> Infer Ty
applyTo fsp tf x = resolve tf >>= \tf' -> case unwindApp tf' of
  (TyCon (Name "->"), [a, b]) -> do
    ta <- inferFor (Just a) x >>= openFor a
    unify (exprSpan x) a ta
    pure b
  _ -> do
    ta     <- inferOpen Nothing x
    result <- freshMeta
    unify fsp (tyFun ta result) tf'
    pure result

-- * Records

-- Fields belong to a record, and several records can have a field of the same name. So the
-- type of a value decides what @m.text@ is. If it isn't known yet and there are several
-- records in scope that it could be, that waits until more has been inferred, at most until
-- the type of the value would be generalised.

-- | The types of some fields of a value, given its type and the constructors in scope that
-- have all of these fields.
fieldTypes :: Span -> Ty -> [Name] -> [Name] -> Infer [Ty]
fieldTypes sp te fs cons = do
  t <- zonk te
  case (fst (unwindApp t), cons) of
    (TyMeta _, [])    -> throwError (TypeError sp ("no record in scope has " <> theFields fs <> spacesHint fs))
    (TyMeta _, [c])   -> ofRecord c
    (TyMeta _, _)     -> do
      ts <- traverse (const freshMeta) fs
      postpone (Pending sp te (zip fs ts) cons)
      pure ts
    (TyCon owner, _)  -> do
      infos <- for cons $ \c -> (,) c <$> lookupCon sp c
      case [ c | (c, ci) <- infos, conOwner ci == owner ] of
        c : _ -> ofRecord c
        []    -> noField t owner
    _                 -> throwError . TypeError sp $
      "a value of the type " <> T.concat (renderTys [t]) <> " has no fields"
  where
    ofRecord :: Name -> Infer [Ty]
    ofRecord c = do
      ci <- lookupCon sp c
      at <- place sp
      evidence $ #records %~ Map.insert at (Record c (conFields ci))
      (ts, result) <- splitFun (conArity ci) . snd <$> instantiate (conScheme ci)
      unify sp result te
      let types = Map.fromList (zip (conFields ci) ts)
      for fs $ \f -> maybe (throwError (TypeError sp "internal error: a field without a type")) pure (Map.lookup f types)

    noField :: Ty -> Name -> Infer a
    noField t owner = do
      siblings <- asks (filter ((== owner) . conOwner) . Map.elems . (^. #envCons))
      here     <- asks (^. #envModule)
      let own = concatMap conFields siblings
      throwError . TypeError sp $ if
        | owner == Name "->" -> "a function has no fields" <> spacesHint fs
        -- Those of other modules may be private.
        | not (null own), Global m _ <- owner, m /= here, all (`elem` own) fs ->
            "the fields of '" <> unName owner <> "' are private to the module '" <> m <> "'"
        | null own  -> "a value of the type " <> T.concat (renderTys [t]) <> " has no fields"
        | otherwise -> "'" <> unName owner <> "' has no " <> theFields' [ f | f <- fs, f `notElem` own ]
            <> "; it has " <> quoted own

theFields, theFields' :: [Name] -> Text
theFields fs = (if length fs == 1 then "the " else "all of the ") <> theFields' fs
theFields' fs = (if length fs == 1 then "field " else "fields ") <> quoted fs

quoted :: [Name] -> Text
quoted ns = T.intercalate ", " [ "'" <> unName n <> "'" | n <- ns ]

-- | For what may have been meant as a composition.
spacesHint :: [Name] -> Text
spacesHint = \case
  [_] -> "\n(to compose functions, put spaces around the dot)"
  _   -> ""

-- | Run a computation one level deeper, and decide what was postponed in it as far as
-- that can't wait: the types of values that are about to be generalised. If they can get
-- constraints, those that are left for them are returned.
settling :: Bool -> Infer a -> Infer (a, [Wanted])
settling canAbstract m = inLevel ((,) <$> m <*> settle canAbstract)

settle :: Bool -> Infer [Wanted]
settle canAbstract = do
  takePending >>= go
  takeWanted >>= map concat . traverse solve
  where
    solve :: Wanted -> Infer [Wanted]
    solve w = do
      let TyPred c p = wantedBy w
      t   <- zonk p
      cur <- gets (^. #curLevel)
      let answer d = [] <$ evidence (#found %~ IntMap.insert (wantedId w) d)
      case unwindApp t of
        (TyCon n, args) -> asks (Map.lookup (c, n) . (^. #envInstances)) >>= \case
          Nothing   -> noInstance w c n
          Just inst -> do
            let with = replaceBound (Map.fromList (zip (instVars inst) args))
            subs <- for (instContext inst) $ \(TyPred c' q) -> do
              i <- freshId
              pure (Wanted i (wantedAt w) (TyPred c' (with q)))
            rest <- concat <$> traverse solve subs
            _ <- answer (DictInst (instName inst) (map (DictRef . wantedId) subs))
            pure rest
        (TyRigid n _, []) -> asks (\env -> [ d | Given c' t' d <- env ^. #envGivens, c' == c, t' == t ]) >>= \case
          d : _ -> answer d
          []    -> throwError . TypeError (wantedAt w) $
            "this needs an instance of '" <> unName c <> "' for the type '" <> unName n <> "'"
              <> "\n(add the constraint to the signature or the instance: " <> unName c <> " " <> unName n <> " => ...)"
        (h@(TyMeta _), args) -> do
          lvl    <- levelOf h
          broken <- not . null <$> foundErrors
          if | lvl < cur                -> [] <$ wantAgain w
             | canAbstract && null args -> pure [w]
             | broken                   -> pure []
             | otherwise                -> throwError (undetermined w c)
        (_, args) | not (null args) -> do
          names <- pure (renderTys [t])
          throwError . TypeError (wantedAt w) $
            "this needs an instance of '" <> unName c <> "' for " <> T.concat names
              <> ", and nothing says that there is one for every " <> renderTy' (fst (unwindApp t))
        _ -> throwError (undetermined w c)

    renderTy' h = T.concat (renderTys [h])

    noInstance :: Wanted -> Name -> Name -> Infer a
    noInstance w c n = throwError . TypeError (wantedAt w) $ if n == Name "->"
      then "functions have no instance of '" <> unName c <> "'"
      else "the type '" <> unName n <> "' has no instance of '" <> unName c <> "'" <> case n of
        Global m _ | m `notElem` compilerModules && c `elem` derivable ->
          "\n(add it where the type is declared: deriving (" <> unName c <> "))"
        _ -> ""

    go ps = do
      -- What one is can tell what another one is.
      waiting <- fmap concat . for ps $ \p -> do
        t <- zonk (pendingValue p)
        case fst (unwindApp t) of
          TyMeta _ -> pure [p]
          _        -> do
            ts <- fieldTypes (pendingAt p) t (map fst (pendingFields p)) (pendingCons p)
            for_ (zip ts (pendingFields p)) $ \(expected, (_, actual)) -> unify (pendingAt p) expected actual
            pure []
      if length waiting < length ps then go waiting else for_ waiting leave
    leave p = do
      lvl <- zonk (pendingValue p) >>= levelOf . fst . unwindApp
      cur <- gets (^. #curLevel)
      -- After another error the type may only be unknown because of that.
      broken <- not . null <$> foundErrors
      when (lvl >= cur && not broken) . throwError . TypeError (pendingAt p) $
        "several records have " <> theFields (map fst (pendingFields p)) <> ": " <> quoted (pendingCons p)
          <> "\n(say which one it is with a type signature or an annotation)"
      for_ (pendingFields p) $ lowerTo lvl . snd
      postpone p

-- | A constraint on a type that nothing says anything about.
undetermined :: Wanted -> Name -> TypeError
undetermined w c = TypeError (wantedAt w) $
  "it is not known for which type this needs an instance of '" <> unName c <> "'"
    <> "\n(say which with a type signature or an annotation)"

litType :: Literal -> Ty
litType = \case
  LInt _    -> tyInt
  LChar _   -> tyChar
  LString _ -> tyString

valueType :: Span -> Name -> Infer Ty
valueType sp n = asks (Map.lookup n . (^. #envValues)) >>= \case
  Just sch -> do
    grp <- asks (Map.lookup n . (^. #envGroup))
    for_ grp $ \gid -> do
      at <- place sp
      evidence $ #uses %~ Map.insert at (UseGroup gid)
    instantiateAt sp sch
  Nothing  -> throwError (TypeError sp (what <> " not in scope: '" <> unName n <> "'"))
  where
    what = if isOperatorName n then "operator" else "variable"

-- | A copy of a scheme's type for what is at a span, which wants its constraints.
instantiateAt :: Span -> Scheme -> Infer Ty
instantiateAt sp sch = do
  (ps, t) <- instantiate sch
  unless (null ps) $ do
    ds <- traverse (want sp) ps
    at <- place sp
    evidence $ #uses %~ Map.insert at (UseDicts ds)
  pure t

conType :: Span -> Name -> Infer Ty
conType sp n = lookupCon sp n >>= map snd . instantiate . conScheme

lookupCon :: Span -> Name -> Infer ConInfo
lookupCon sp n = asks (Map.lookup n . (^. #envCons)) >>= \case
  Just ci -> pure ci
  Nothing -> throwError (TypeError sp ("data constructor not in scope: '" <> unName n <> "'"))

-- * Patterns

-- | The types of a list of patterns, and the variables they bind.
inferPats :: [Pat] -> Infer ([Ty], [(Name, Ty)])
inferPats ps = do
  rs <- traverse inferPat ps
  pure (map fst rs, concatMap snd rs)

inferPat :: Pat -> Infer (Ty, [(Name, Ty)])
inferPat = \case
  PVar _ n -> do
    t <- freshMeta
    pure (t, [(n, t)])
  PWild _ -> do
    t <- freshMeta
    pure (t, [])
  PAs _ n p -> do
    (t, binds) <- inferPat p
    pure (t, (n, t) : binds)
  PLit _ l -> pure (litType l, [])
  PCon sp n ps -> do
    ci <- lookupCon sp n
    t  <- snd <$> instantiate (conScheme ci)
    when (conArity ci /= length ps) $
      throwError . TypeError sp $
        "constructor '" <> unName n <> "' takes " <> show (conArity ci)
          <> " arguments, but has " <> show (length ps)
    rs <- traverse inferPat ps
    let (fieldTys, result) = splitFun (conArity ci) t
    for_ (zip3 ps fieldTys (map fst rs)) $ \(p, expected, actual) ->
      unify (patSpan p) expected actual
    pure (result, concatMap snd rs)
  PRecord sp _ _ -> throwError (TypeError sp "internal error: unresolved record pattern")
  PTuple _ ps -> do
    (ts, binds) <- inferPats ps
    pure (tyTuple ts, binds)
  PList _ ps -> do
    element <- freshMeta
    rs <- traverse inferPat ps
    for_ (zip ps rs) $ \(p, (t, _)) -> unify (patSpan p) element t
    pure (tyList element, concatMap snd rs)
  POpSeq sp _ -> throwError (TypeError sp "internal error: unresolved pattern operator sequence")

-- | The first @k@ argument types of a function type, and what is left.
splitFun :: Int -> Ty -> ([Ty], Ty)
splitFun k t
  | k <= 0 = ([], t)
  | otherwise = case unwindApp t of
      (TyCon (Name "->"), [a, b]) -> let (as, r) = splitFun (k - 1) b in (a : as, r)
      _                           -> ([], t)

-- * Classes

-- | Add the classes that are declared, and their methods as values.
withClasses :: [Decl] -> Infer Env
withClasses ds = do
  env <- ask
  let kinds = inferClassKinds (Map.map kindsOf (env ^. #envTypes)) ds
      kindFor c = Map.findWithDefault KType c kinds
      bare = [ (c, ClassInfo (kindFor c) (if c `elem` cyclic then [] else [ s | Pred _ s _ <- ctx ]) [] Set.empty) | DClass _ ctx c _ _ <- ds ]
      env1 = env & #envClasses .~ Map.fromList bare
  for_ [ (s, c) | DClass s _ c _ _ <- ds, c `elem` cyclic ] $ \(s, c) ->
    report (TypeError s ("the class '" <> unName c <> "' is its own superclass"))
  local (const env1) $ do
    infos <- for [ (ctx, c, v, body) | DClass _ ctx c v body <- ds ] $ \(ctx, c, v, body) -> do
      for_ ctx $ \(Pred sp s _) -> recording (lookupClass sp s)
      ms <- for [ (m, t) | DSig _ ns t <- body, m <- ns ] $ \(m, t) ->
        (,) m . fromMaybe poison <$> recording (method c v t)
      let info = ClassInfo (kindFor c) (foldMap (^. #classSupers) (lookup' c bare)) ms (Set.fromList [ m | DFun _ m _ <- body ])
      evidence $ #dictTypes %~ (DictType c (info ^. #classSupers) (map fst ms) :)
      pure (c, info)
    pure $ env1
      & #envClasses .~ Map.fromList infos
      & extendValues (Map.fromList (concatMap ((^. #classMethods) . snd) infos))
  where
    lookup' c cs' = Map.lookup c (Map.fromList cs')
    cyclic = concat [ grp | (grp, True) <- components [ (c, c, [ s | Pred _ s _ <- ctx ]) | DClass _ ctx c _ _ <- ds ] ]
    method c v t = do
      k <- asks (maybe KType (^. #classKind) . Map.lookup c . (^. #envClasses))
      when (k == KRow) . throwError . TypeError (typeSpan t) $
        "the variable of a class is a type or a type constructor, so '" <> unName v <> "' can't be a row of effects here"
      sch <- schemeWith [(v, k)] t
      pure $ case sch of
        Forall vs ps t' -> Forall vs (TyPred c (TyBound v) : ps) t'

-- | An instance to check: where it is, its module, class and the type constructor it is for,
-- that type, and the methods.
data Instance = Instance Span Text Name Name Ty [Decl]

-- | Add the instances that are declared or derived.
withInstances :: [Decl] -> Infer (Env, [Instance])
withInstances ds = do
  written <- fmap catMaybes . for ds $ \case
    DInstance s m ctx c t body -> recording $ do
      k  <- (^. #classKind) <$> lookupClass s c
      t' <- instanceType s k t
      ps <- traverse (constraint (fst t')) ctx
      pure (Instance s m c (conOf (snd t')) (snd t') body, varsOf (snd t'), ps, [])
    _ -> pure Nothing
  derived <- fmap concat . for ds $ \case
    DData _ n ps cons cls -> fmap catMaybes . for cls $ \(s, c) -> recording $ do
      _ <- lookupClass s c
      unless (c `elem` derivable) . throwError . TypeError s $
        "instances of '" <> unName c <> "' can't be derived, only those of " <> quoted derivable
      env <- ask
      let vs     = map paramName ps
          t      = foldl' TyApp (TyCon n) (map TyBound vs)
          fields = concat [ fst (splitFun (conArity ci) ft) | ConDecl _ k _ _ <- cons, Just ci <- [Map.lookup k (env ^. #envCons)]
                          , Forall _ _ ft <- [conScheme ci] ]
      pure (Instance s (moduleOf n) c n t (derivedMethods s c cons), vs, [], fields)
    _ -> pure []
  let every = written <> derived
      byKey = Map.fromListWith (\_ earlier -> earlier)
        [ ((c, n), (InstInfo (instanceName i) vs ps, c, fields)) | (i@(Instance _ _ c n _ _), vs, ps, fields) <- every ]
  -- Only the first instance for a type counts.
  kept <- foldM (\(seen, acc) (i@(Instance s _ c n _ _), _, _, _) ->
    if (c, n) `Set.member` seen
      then do
        report (TypeError s ("there is already an instance of '" <> unName c <> "' for the type '" <> unName n <> "'"))
        pure (seen, acc)
      else pure (Set.insert (c, n) seen, i : acc)) (Set.empty, []) every
  env <- ask
  pure (env & #envInstances .~ contexts byKey, reverse (snd kept))
  where
    conOf t = case unwindApp t of
      (TyCon n, _) -> n
      _            -> Name "?"
    varsOf t = [ v | TyBound v <- snd (unwindApp t) ]

    -- What derived instances need for the variables of their types follows from the types of
    -- the fields. Those can have derived instances too, so this starts with nothing and
    -- repeats until nothing is added.
    contexts insts
      | insts' == insts = Map.map (\(i, _, _) -> i) insts
      | otherwise       = contexts insts'
      where
        insts' = Map.map (\(i, c, fields) -> case fields of
          [] -> (i, c, fields)
          _  -> (i { instContext = [ TyPred c (TyBound v) | v <- instVars i, v `elem` concatMap (needs c) fields ] }, c, fields)) insts
        needs c t = case unwindApp t of
          (TyBound v, []) -> [v]
          (TyCon n, args) | Just (i, _, _) <- Map.lookup (c, n) insts ->
            concat [ needs c' a | TyPred c' (TyBound v) <- instContext i, (v', a) <- zip (instVars i) args, v == v' ]
          _ -> []

-- | The type of an instance is a type constructor applied to different variables.
instanceType :: Span -> Kind -> Type -> Infer (TypeVars, Ty)
instanceType s k t = do
  info <- case spine t of
    (TCon _ n, _) -> asks (Map.lookup n . (^. #envTypes))
    _             -> pure Nothing
  case info of
    Just Synonym{} -> throwError (TypeError s "an instance can't be for a type synonym; name the type it stands for")
    _              -> pass
  (vars, t') <- typeWithVars Map.empty k t
  case unwindApp t' of
    (TyCon _, args) | vs <- [ v | TyBound v <- args ], length vs == length args, length (ordNub vs) == length vs -> pure (vars, t')
    _ -> throwError (TypeError s "an instance has to be for a type with a different variable for each parameter, as in Eq (Maybe a)")

instanceName :: Instance -> Name
instanceName (Instance _ m c n _ _) = Global m (nameIn m c <> " " <> nameIn m n)

-- | A name as part of another one of a module, so that it can't be mixed up with others.
nameIn :: Text -> Name -> Text
nameIn m n = case n of
  Global m' t | m' /= m -> m' <> "." <> t
  _                     -> unName n

-- | Check the defaults of a class's methods.
checkDefaults :: Decl -> Infer ()
checkDefaults = \case
  DClass _ _ c _ body -> local (#envModule .~ moduleOf c) $ do
    ms <- asks (foldMap (^. #classMethods) . Map.lookup c . (^. #envClasses))
    for_ body $ \case
      DFun s m clauses -> for_ (Map.lookup m (Map.fromList ms)) $ \sch -> do
        _ <- recording (checkSigned s sch clauses)
        evidence $ #functions %~ (DFun s (defaultName c m) clauses :)
      _ -> pass
  _ -> pass

defaultName :: Name -> Name -> Name
defaultName c m = Global (moduleOf c) (unName m <> " of " <> unName c <> " by default")

checkInstance :: Instance -> Infer ()
checkInstance i@(Instance s m c n t body) = local (#envModule .~ m) $ do
  env <- ask
  for_ ((,) <$> Map.lookup c (env ^. #envClasses) <*> Map.lookup (c, n) (env ^. #envInstances)) $ \(cls, inst) -> do
    let ms    = cls ^. #classMethods
        given = Map.fromList [ (unName f, (sp, clauses)) | DFun sp f clauses <- body ]
        self  = instanceName i
    for_ [ (sp, f) | DFun sp f _ <- body, unName f `notElem` map (unName . fst) ms ] $ \(sp, f) ->
      report (TypeError sp ("the class '" <> unName c <> "' has no method '" <> unName f <> "'"))
    -- The superclasses, given the context.
    supers <- recording . inLevel $ do
      (ps, t') <- skolemize (Forall (instVars inst) (instContext inst) t)
      withGivens s ps $ do
        ds <- for (cls ^. #classSupers) $ \c' -> want s (TyPred c' t')
        ds <$ settle False
    at <- place s
    names <- gets (Map.findWithDefault [] at . (^. #abstracts) . (^. #evidenceSt))
    let missing = [ f | (f, _) <- ms, Map.notMember (unName f) given, f `Set.notMember` classDefaults cls ]
    unless (null missing) . report . TypeError s $
      "this instance needs a definition of " <> quoted missing
    fs <- for ms $ \(f, sch) -> do
      let own = Global m (unName f <> " of " <> unName self)
      case Map.lookup (unName f) given of
        Just (sp, clauses) -> do
          _ <- recording (checkSigned sp (methodAt inst sch) clauses)
          evidence $ #functions %~ (DFun sp own clauses :)
          pure (f, fromMaybe own (standsFor (env ^. #envValues) inst clauses))
        Nothing -> do
          let e = EApp noSpan (EVar noSpan (defaultName c f)) (foldl' (EApp noSpan) (EVar noSpan self) (map (EVar noSpan) names))
          evidence $ #functions %~ (DFun noSpan own [Clause noSpan (map (PVar noSpan) names) (Rhs noSpan (Unguarded e) [])] :)
          pure (f, own)
    evidence $ (#instances %~ ((self, names, c, fold supers, map snd fs) :))
      . (#methods %~ Map.union (Map.fromList [ ((self, f), g) | (f, g) <- fs ]))
  where
    -- A method that is just another function, like the primitives for Int. If it needs no
    -- dictionaries, it can be used directly.
    standsFor values inst = \case
      [Clause _ [] (Rhs _ (Unguarded (EVar _ g@Global{})) [])]
        | null (instContext inst), Just (Forall _ [] _) <- Map.lookup g values -> Just g
      _ -> Nothing

    -- The type of a method in this instance. Its other variables may have the same names as
    -- those of the instance.
    methodAt inst (Forall vs ps mt) = Forall (instVars inst <> map renamed others) (instContext inst <> map onPred (drop 1 ps)) (with mt)
      where
        others    = drop 1 vs
        renamed v = if v `elem` instVars inst then Name (unName v <> "'") else v
        with      = replaceBound (Map.fromList (zip (take 1 vs) [t] <> [ (v, TyBound (renamed v)) | v <- others ]))
        onPred (TyPred c' p) = TyPred c' (with p)
