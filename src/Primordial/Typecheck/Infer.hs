{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE MultiWayIf        #-}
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
                    , (.~)
                    , (^.)
                    )

import Data.List ( zip3 )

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
                                  )
import Primordial.Typecheck.Kinds ( Kind( KRow, KType )
                                  , KindSig( KindSig )
                                  , inferKinds
                                  , rowVars
                                  , spine
                                  )
import Primordial.Typecheck.Monad
import Primordial.Typecheck.Records ( Record( Record )
                                    , moduleOf
                                    )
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
  let prims = Env Map.empty (Map.fromList [ (n, DataType (KindSig [] KType) []) | n <- builtinPrimTypes ]) Map.empty mainModule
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
        [ (n, DataType (kindSig n ps) (covariant n ps)) | DData _ n ps _ <- ds ]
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
        toTyOrRow vars t
      _              -> pass

-- | For the types that are declared, whether each is covariant in each of its
-- parameters: these occur only as values it holds or produces, never as ones
-- it takes. It is the greatest solution, as the types can be recursive.
covariance :: Map Name TypeInfo -> [Decl] -> Map Name [Bool]
covariance known ds = go (Map.fromList [ (n, map (const True) vs) | (n, vs, _) <- types' ])
  where
    types' = [ (n, map paramName vs, concat [ ts | ConDecl _ _ _ ts <- cons ]) | DData _ n vs cons <- ds ]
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
  DData _ owner ps cds -> declVars owner ps >>= \vars -> for cds $ \(ConDecl _ c names fields) -> do
    let vs       = map paramName ps
        siblings = [ n | ConDecl _ n _ _ <- cds ]
        result   = foldl' TyApp (TyCon owner) (map TyBound vs)
    scheme <- recording (traverse (toTy vars) fields) <&> \case
      Just tys -> Forall vs (foldr tyFun result tys)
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
-- of effects can only be an argument, or what a synonym stands for.
toTy :: TypeVars -> Type -> Infer Ty
toTy vars t = convert 64 vars t >>= typeOr (misplacedRow t)

toTyOrRow :: TypeVars -> Type -> Infer Ty
toTyOrRow vars t = snd <$> convert 64 vars t

-- | Convert a type or a row, and say which it is. The number limits how deep synonyms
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
  t               -> case spine t of
    (TCon sp n, args) -> asks (Map.lookup n . (^. #envTypes)) >>= \case
      Nothing   -> throwError (TypeError sp ("type not in scope: '" <> unName n <> "'"))
      Just info -> do
        let KindSig ks kind = kindsOf info
        when (length ks /= length args) $ arityError sp n (length ks) (length args)
        args' <- for (zip ks args) $ \(k, a) -> argument n k a
        case info of
          DataType _ _ -> pure (kind, foldl' TyApp (TyCon n) args')
          Synonym _ ps body
            | fuel <= 0 -> throwError (TypeError sp ("type synonym '" <> unName n <> "' expands forever"))
            | otherwise -> convert (fuel - 1) (Map.fromList (zip ps (zip ks args'))) body
    -- A variable can stand for a type constructor, but not for one that takes a row.
    (h, args)         -> do
      h'    <- type' h
      args' <- traverse type' args
      pure (KType, foldl' TyApp h' args')
  where
    type' :: Type -> Infer Ty
    type' t = convert fuel vars t >>= typeOr (misplacedRow t)

    argument :: Name -> Kind -> Type -> Infer Ty
    argument n want a = convert fuel vars a >>= \(k, t) -> case (want, k) of
      (KType, KRow)
        | TVar _ _ <- a -> throwError (misplacedRow a)
        | otherwise     -> throwError . TypeError (typeSpan a) $
            "'" <> unName n <> "' takes a type here, not a row of effects" <> marking n
      (KRow, KType)     -> throwError . TypeError (typeSpan a) $
        "'" <> unName n <> "' takes a row of effects here, not a type" <> asRow a
      _                 -> pure t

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
    arityError :: Span -> Name -> Int -> Int -> Infer a
    arityError sp n want have = throwError . TypeError sp $
      "type '" <> unName n <> "' takes " <> count want <> ", but is given " <> show have
    count :: Int -> Text
    count k = show k <> (if k == 1 then " argument" else " arguments")

typeOr :: TypeError -> (Kind, Ty) -> Infer Ty
typeOr e = \case
  (KType, t) -> pure t
  (KRow, _)  -> throwError e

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
schemeOfType t = do
  sigs <- asks (Map.map kindsOf . (^. #envTypes))
  let vs   = ordNub (typeVars t)
      rows = rowVars sigs t
  body <- toTy (boundVars [ (v, if v `Set.member` rows then KRow else KType) | v <- vs ]) t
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
checkSigned sp sch clauses = settling $ do
  expected <- skolemize sch
  actual   <- inferClauses (Just expected) clauses >>= openFor expected
  unify sp expected actual

-- | Infer a group of mutually recursive bindings that have no signatures,
-- and generalise them together.
inferUnsigned :: [(Span, Name, [Clause])] -> Infer [(Name, Scheme)]
inferUnsigned fs = do
  tys <- settling $ do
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
  ERecord sp _ _ -> throwError (TypeError sp "internal error: unresolved record")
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
    _ <- settling $ do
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
      choose sp (Record c (conFields ci))
      (ts, result) <- splitFun (conArity ci) <$> instantiate (conScheme ci)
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
-- that can't wait: the types of values that are about to be generalised.
settling :: Infer a -> Infer a
settling m = inLevel (m <* settle)

settle :: Infer ()
settle = takePending >>= go
  where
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
