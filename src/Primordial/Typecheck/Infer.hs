{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedLabels  #-}
{-# LANGUAGE OverloadedStrings #-}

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
                    , (^.)
                    )

import Data.List ( zip3 )

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set

import Primordial.Syntax.AST
import Primordial.Syntax.Builtins ( builtinDataDecls
                                  , builtinPrimTypes
                                  , builtinSigs
                                  , builtinValue
                                  )
import Primordial.Syntax.Deps     ( BindGroup( BindGroup )
                                  , bindingGroups
                                  )
import Primordial.Typecheck.Monad
import Primordial.Typecheck.Types

-- | Infer the top-level bindings of a module. Errors that were recovered from
-- are recorded in the monad ('report'); the types of the bindings that
-- failed are not meaningful.
inferModule :: Module -> Infer (Map Name Scheme)
inferModule (Module _ _ ds) = do
  env0 <- builtinEnv
  env1 <- extendDecls env0 ds
  local (const env1) (inferBlock ds)

-- | The environment of the built-in types, constructors and values.
builtinEnv :: Infer Env
builtinEnv = do
  let prims = Env Map.empty (Map.fromList [ (n, DataType []) | n <- builtinPrimTypes ]) Map.empty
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
        [ (n, DataType (covariant n vs)) | DData _ n vs _ <- ds ]
        <> Map.fromList [ (n, Synonym vs t) | DType _ n vs t <- ds ])
  cons <- local (const env1) $ do
    traverse_ checkSynonym ds
    concat <$> traverse dataCons ds
  pure (env1 & #envCons %~ Map.union (Map.fromList cons))
  where
    variances = covariance (env ^. #envTypes) ds
    covariant n vs = Map.findWithDefault (map (const False) vs) n variances
    checkSynonym = \case
      DType _ _ vs t -> void . recording $ toTyOrRow (boundVars vs) t
      _              -> pass

-- | For the types that are declared, whether each is covariant in each of its
-- parameters: these occur only as values it holds or produces, never as ones
-- it takes. It is the greatest solution, as the types can be recursive.
covariance :: Map Name TypeInfo -> [Decl] -> Map Name [Bool]
covariance known ds = go (Map.fromList [ (n, map (const True) vs) | (n, vs, _) <- types' ])
  where
    types' = [ (n, vs, concat [ ts | ConDecl _ _ ts <- cons ]) | DData _ n vs cons <- ds ]
          <> [ (n, vs, [t]) | DType _ n vs t <- ds ]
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
          t@TApp{}    -> let (h, args) = spine t in negative neg h <> concat
            [ if c then negative neg a else typeVars a | (a, c) <- zip args (params h <> repeat False) ]
        params = \case
          TCon _ n -> case (Map.lookup n acc, Map.lookup n known) of
            (Just flags, _)                  -> flags
            (Nothing, Just (DataType flags)) -> flags
            _                                -> []
          _ -> []

-- | A type and what it is applied to.
spine :: Type -> (Type, [Type])
spine = go []
  where
    go acc = \case
      TApp _ f x -> go (x : acc) f
      t          -> (t, acc)

dataCons :: Decl -> Infer [(Name, ConInfo)]
dataCons = \case
  DData _ owner vs cds -> for cds $ \(ConDecl _ c fields) -> do
    let siblings = [ n | ConDecl _ n _ <- cds ]
        result   = foldl' TyApp (TyCon owner) (map TyBound vs)
    scheme <- recording (traverse (toTy (boundVars vs)) fields) <&> \case
      Just tys -> Forall vs (foldr tyFun result tys)
      Nothing  -> poison
    pure (c, ConInfo scheme (length fields) owner siblings)
  _ -> pure []

boundVars :: [Name] -> Map Name Ty
boundVars vs = Map.fromList [ (v, TyBound v) | v <- vs ]

-- | Convert a surface type to a 'Ty'. The map gives the type variables in
-- scope. Type constructors must be applied to as many arguments as they
-- take (there are no kinds yet), and synonyms are expanded. A row of effects
-- can only be an argument, or what a synonym stands for.
toTy :: Map Name Ty -> Type -> Infer Ty
toTy vars = \case
  TRow sp _ _ -> throwError (TypeError sp "a row of effects can only be the argument of a type, as in Eff {Console} ()")
  t           -> toTyOrRow vars t

toTyOrRow :: Map Name Ty -> Type -> Infer Ty
toTyOrRow = arg 64
  where
    arg :: Int -> Map Name Ty -> Type -> Infer Ty
    arg fuel vars = \case
      TRow _ ls rest -> do
        traverse_ checkLabel ls
        tyRow (Set.fromList [ n | TCon _ n <- ls ]) <$> traverse (go fuel vars) rest
      t -> go fuel vars t
    checkLabel = \case
      TCon sp n -> asks (Map.lookup n . (^. #envTypes)) >>= \case
        Just (DataType []) -> pass
        _ -> throwError (TypeError sp ("'" <> unName n <> "' can't be an effect: that has to be a data type without parameters"))
      t -> throwError (TypeError (typeSpan t) "an effect has to be a type's name")
    go :: Int -> Map Name Ty -> Type -> Infer Ty
    go fuel vars = \case
      TVar sp n -> case Map.lookup n vars of
        Just t  -> pure t
        Nothing -> throwError (TypeError sp ("type variable not in scope: '" <> unName n <> "'"))
      TFun _ a b  -> tyFun <$> go fuel vars a <*> go fuel vars b
      TList _ a   -> tyList <$> go fuel vars a
      TTuple _ ts -> tyTuple <$> traverse (go fuel vars) ts
      TRow sp _ _ -> throwError (TypeError sp "a row of effects can only be the argument of a type, as in Eff {Console} ()")
      t           -> do
        let (h, args) = spine t
        args' <- traverse (arg fuel vars) args
        case h of
          TCon sp n -> do
            info <- asks (Map.lookup n . (^. #envTypes))
            case info of
              Nothing -> throwError (TypeError sp ("type not in scope: '" <> unName n <> "'"))
              Just (DataType ps)
                | k == length args -> pure (foldl' TyApp (TyCon n) args')
                | otherwise        -> arityError sp n k (length args)
                where k = length ps
              Just (Synonym ps body)
                | length args < length ps -> arityError sp n (length ps) (length args)
                | fuel <= 0 -> throwError (TypeError sp ("type synonym '" <> unName n <> "' expands forever"))
                | otherwise -> do
                    let (now, later) = splitAt (length ps) args'
                    expanded <- arg (fuel - 1) (Map.fromList (zip ps now)) body
                    pure (foldl' TyApp expanded later)
          _ -> do
            h' <- go fuel vars h
            pure (foldl' TyApp h' args')
    arityError :: Span -> Name -> Int -> Int -> Infer a
    arityError sp n want have = throwError . TypeError sp $
      "type '" <> unName n <> "' takes " <> count want <> ", but is given " <> show have
    count :: Int -> Text
    count k = show k <> (if k == 1 then " argument" else " arguments")

-- | The scheme of a type written in a signature or annotation: its type
-- variables are all quantified.
schemeOfType :: Type -> Infer Scheme
schemeOfType t = do
  let vs = ordNub (typeVars t)
  body <- toTy (boundVars vs) t
  pure (Forall vs body)

typeVars :: Type -> [Name]
typeVars = \case
  TVar _ n    -> [n]
  TCon _ _    -> []
  TApp _ f x  -> typeVars f <> typeVars x
  TFun _ a b  -> typeVars a <> typeVars b
  TTuple _ ts -> concatMap typeVars ts
  TList _ a   -> typeVars a
  TRow _ _ r  -> foldMap typeVars r

-- | Run a computation, recording its error if it has one.
recording :: Infer a -> Infer (Maybe a)
recording m = attempt m >>= \case
  Right a -> pure (Just a)
  Left e  -> report e >> pure Nothing

-- | The type of a name whose definition failed to check: it fits anywhere.
poison :: Scheme
poison = Forall [Name "a"] (TyBound (Name "a"))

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
inferGroup sigs (BindGroup members _) = case members of
  [DFun sp n clauses] | Just sch <- Map.lookup n sigs -> do
    _ <- recording (checkSigned sp sch clauses)
    pure (Map.singleton n sch)
  _ -> do
    let fs = [ (sp, n, cs') | DFun sp n cs' <- members ]
    r <- recording (inferUnsigned fs)
    pure . Map.fromList $ case r of
      Just schemes -> schemes
      Nothing      -> [ (n, poison) | (_, n, _) <- fs ]

-- | Check a binding against its signature.
checkSigned :: Span -> Scheme -> [Clause] -> Infer ()
checkSigned sp sch clauses = inLevel $ do
  expected <- skolemize sch
  actual   <- inferClauses (Just expected) clauses >>= openFor expected
  unify sp expected actual

-- | Infer a group of mutually recursive bindings that have no signatures,
-- and generalise them together.
inferUnsigned :: [(Span, Name, [Clause])] -> Infer [(Name, Scheme)]
inferUnsigned fs = do
  tys <- inLevel $ do
    metas <- traverse (const freshMeta) fs
    let mono = Map.fromList (zip [ n | (_, n, _) <- fs ] (map monoScheme metas))
    local (extendValues mono) . for_ (zip fs metas) $ \((sp, _, clauses), m) -> do
      t <- inferClauses Nothing clauses
      unify sp m t
    pure metas
  schemes <- traverse generalize tys
  pure (zip [ n | (_, n, _) <- fs ] schemes)

extendValues :: Map Name Scheme -> Env -> Env
extendValues m = #envValues %~ Map.union m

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
  e -> infer e

infer :: Expr -> Infer Ty
infer = \case
  EVar sp n -> valueType sp n
  ECon sp n -> conType sp n
  ELit _ l  -> pure (litType l)
  EApp _ f x -> do
    tf <- infer f
    applyTo (exprSpan f) tf x
  e@ELam{} -> inferFor Nothing e
  ELet _ ds b -> do
    schemes <- inferBlock ds
    local (extendValues schemes) (infer b)
  EIf _ c t e -> do
    tc <- infer c
    unify (exprSpan c) tyBool tc
    tt <- inferOpen Nothing t
    te <- inferOpen Nothing e
    unify (exprSpan e) tt te
    pure tt
  ECase _ scrutinee alts -> do
    ts     <- infer scrutinee
    result <- freshMeta
    for_ alts $ \(CaseAlt _ p rhs@(Rhs rsp _ _)) -> do
      (tp, binds) <- inferPat p
      unify (patSpan p) ts tp
      tr <- local (extendValues (monoBinds binds)) (inferRhs Nothing rhs)
      unify rsp result tr
    pure result
  ETuple _ es -> tyTuple <$> traverse (inferOpen Nothing) es
  EList _ es -> do
    element <- freshMeta
    for_ es $ \e -> inferOpen Nothing e >>= unify (exprSpan e) element
    pure (tyList element)
  EAnn _ e t -> do
    sch <- schemeOfType t
    _ <- inLevel $ do
      expected <- skolemize sch
      actual   <- inferFor (Just expected) e >>= openFor expected
      unify (exprSpan e) expected actual
    instantiate sch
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

litType :: Literal -> Ty
litType = \case
  LInt _    -> tyInt
  LChar _   -> tyChar
  LString _ -> tyString

valueType :: Span -> Name -> Infer Ty
valueType sp n = asks (Map.lookup n . (^. #envValues)) >>= \case
  Just sch -> instantiate sch
  Nothing  -> throwError (TypeError sp (what <> " not in scope: '" <> unName n <> "'"))
  where
    what = if isOperatorName n then "operator" else "variable"

conType :: Span -> Name -> Infer Ty
conType sp n = lookupCon sp n >>= instantiate . conScheme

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
  PLit _ l -> pure (litType l, [])
  PCon sp n ps -> do
    ci <- lookupCon sp n
    t  <- instantiate (conScheme ci)
    when (conArity ci /= length ps) $
      throwError . TypeError sp $
        "constructor '" <> unName n <> "' takes " <> show (conArity ci)
          <> " arguments, but has " <> show (length ps)
    rs <- traverse inferPat ps
    let (fieldTys, result) = splitFun (conArity ci) t
    for_ (zip3 ps fieldTys (map fst rs)) $ \(p, expected, actual) ->
      unify (patSpan p) expected actual
    pure (result, concatMap snd rs)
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
