{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections     #-}

-- | From the checked surface syntax to "Primordial.Codegen.Core".
--
-- The input must have passed the scope check, type check and exhaustiveness
-- check: this pass resolves names to locals, globals, constructors and
-- primitives, compiles patterns, and removes sugar, but reports few errors of
-- its own.
module Primordial.Codegen.Desugar
  ( Program(..)
  , globalText
  , desugarModule
  ) where

import Primordial.Prelude

import qualified Data.Char       as C
import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set

import Primordial.Codegen.Core    ( CPat(..)
                                  , Core(..)
                                  , Prim(..)
                                  , alt
                                  )
import Primordial.Syntax.AST
import Primordial.Syntax.Builtins ( builtinDataDecls
                                  , builtinValue
                                  )
import Primordial.Syntax.Deps     ( components
                                  , declFreeVars
                                  )

-- | The top-level definitions of a program.
newtype Program = Program { programGlobals :: [(Text, Core)] }
  deriving (Eq, Show)

-- | What a top-level definition is called in Core.
globalText :: Name -> Text
globalText = \case
  Global m t -> m <> "." <> t
  n          -> writtenName n

type M = StateT Int (Either Text)

data ConInfo = ConInfo
  { ciTag   :: !Int
  , ciArity :: !Int
  , ciMulti :: !Bool   -- ^ the type has more than one constructor
  }

data Env = Env
  { eLocals  :: Map Name Int
  , eGlobals :: Set Name
  , eCons    :: Map Name ConInfo
  , eSpecial :: Set Name   -- ^ prelude names with a direct translation: @&&@, @||@, @otherwise@
  }

-- | What a variable refers to.
data Head
  = HLocal Int
  | HGlobal Name
  | HPrim Prim Int
  | HIdentity            -- ^ @ord@ and @chr@: the representation is shared

fresh :: M Int
fresh = state (\n -> (n, n + 1))

failWith :: Text -> M a
failWith = lift . Left

primTable :: Map Name (Maybe Prim, Int)
primTable = Map.fromList . concatMap (\(n, p) -> [(n, p), (builtinValue n, p)]) $
  [ (Name "+", (Just PAdd, 2)), (Name "-", (Just PSub, 2)), (Name "*", (Just PMul, 2))
  , (Name "div", (Just PDiv, 2)), (Name "mod", (Just PMod, 2))
  , (Name "negate", (Just PNeg, 1))
  , (Name "==", (Just PEq, 2)), (Name "/=", (Just PNe, 2))
  , (Name "<", (Just PLt, 2)), (Name "<=", (Just PLe, 2))
  , (Name ">", (Just PGt, 2)), (Name ">=", (Just PGe, 2))
  , (Name "primEq", (Just PEq, 2)), (Name "primNe", (Just PNe, 2))
  , (Name "primLt", (Just PLt, 2)), (Name "primLe", (Just PLe, 2))
  , (Name "primGt", (Just PGt, 2)), (Name "primGe", (Just PGe, 2))
  , (Name "bitAnd", (Just PBitAnd, 2)), (Name "bitOr", (Just PBitOr, 2))
  , (Name "shiftL", (Just PShl, 2)), (Name "shiftR", (Just PShr, 2))
  , (Name "primStrLen", (Just PStrLen, 1)), (Name "primStrAt", (Just PStrAt, 2))
  , (Name "primStrFromList", (Just PStrFromList, 1))
  , (Name "primStrSlice", (Just PStrSlice, 3))
  , (Name "primStrAppend", (Just PStrAppend, 2))
  , (Name "seq", (Just PSeq, 2))
  , (Name "ord", (Nothing, 1)), (Name "chr", (Nothing, 1))
  ]

-- | Desugar a module. The first argument is the set of names defined by the
-- prelude that are translated directly: saturated @&&@ and @||@ become
-- conditionals, and a guard that is @otherwise@ disappears.
desugarModule :: Set Name -> Module -> Either Text Program
desugarModule special (Module _ _ ds) = evalStateT go 0
  where
    go = Program <$> for funs (\(n, clauses) -> (globalText n,) <$> funCore env n clauses)
    funs = [ (n, clauses) | DFun _ n clauses <- ds ]
    env  = Env
      { eLocals  = Map.empty
      , eGlobals = Set.fromList (map fst funs)
      , eCons    = conTable (builtinDataDecls <> ds)
      , eSpecial = special `Set.intersection` Set.fromList (map fst funs)
      }

conTable :: [Decl] -> Map Name ConInfo
conTable ds = Map.fromList
  [ (n, ConInfo tag (length ts) (length cons > 1))
  | DData _ _ _ cons _ <- ds
  , (tag, ConDecl _ n _ ts) <- zip [0 ..] cons
  ]

-- * Definitions

-- | A function (or a value, for no patterns) from its equations.
funCore :: Env -> Name -> [Clause] -> M Core
funCore env name clauses = case clauses of
  [Clause _ [] rhs] -> do
    body <- rhsCore env rhs
    pure (alt body failure)
  Clause _ ps0 _ : _ -> do
    params <- traverse (const fresh) ps0
    arms   <- for clauses $ \(Clause _ ps rhs) -> do
      (pats, bs) <- unzip <$> traverse (patCore env) ps
      body       <- rhsCore (extend (concat bs) env) rhs
      pure (foldr (\(v, p) k -> CMatch v p k) body (zip params pats))
    pure (CLam params (foldr alt failure arms))
  [] -> failWith ("no equations for " <> unName name)
  where
    failure = CError ("non-exhaustive patterns in " <> unName name)

extend :: [(Name, Int)] -> Env -> Env
extend bs env = env { eLocals = Map.union (Map.fromList bs) (eLocals env) }

-- | A right-hand side; may 'CFail' when its guards all fail.
rhsCore :: Env -> Rhs -> M Core
rhsCore env (Rhs _ body ws) = bindDecls env ws $ \env' -> case body of
  Unguarded e -> expr env' e
  Guarded gs  -> foldr (guardedBy env') (pure CFail) gs
  where
    guardedBy env' (Guard _ c e) rest
      | always env' c = expr env' e
      | otherwise     = alt <$> (CGuard <$> expr env' c <*> expr env' e) <*> rest
    always env' = \case
      EVar _ n -> unName n == "otherwise" && n `Set.member` eSpecial env' && Map.notMember n (eLocals env')
      _        -> False

-- | Bind a block of declarations around whatever the continuation builds.
bindDecls :: Env -> [Decl] -> (Env -> M Core) -> M Core
bindDecls env ds k
  | null funs = k env
  | otherwise = do
      ids <- traverse (const fresh) funs
      let env'  = extend (zip (map fst funs) ids) env
          idOf  = Map.fromList (zip (map fst funs) ids)
          bound = Set.fromList (map fst funs)
          nodes = [ (d, n, Set.toList (declFreeVars d `Set.intersection` bound))
                  | d@(DFun _ n _) <- ds ]
      wraps <- for (components nodes) $ \(grp, cyclic) -> do
        rhss <- for [ (n, clauses) | DFun _ n clauses <- grp ] $ \(n, clauses) ->
          (idOf Map.! n,) <$> funCore env' n clauses
        pure $ if cyclic
          then CLetRec rhss
          else \b -> foldr (\(i, r) acc -> CLet i r acc) b rhss
      body <- k env'
      pure (foldr ($) body wraps)
  where
    funs = [ (n, clauses) | DFun _ n clauses <- ds ]

-- * Patterns

patCore :: Env -> Pat -> M (CPat, [(Name, Int)])
patCore env = \case
  PVar _ n   -> (\i -> (CPBind i, [(n, i)])) <$> fresh
  PWild _    -> pure (CPAny, [])
  PAs _ n p  -> do
    i        <- fresh
    (cp, bs) <- patCore env p
    pure (CPAs i cp, (n, i) : bs)
  PLit _ l   -> pure (litPat l, [])
  PCon _ n ps -> case Map.lookup n (eCons env) of
    Nothing -> failWith ("unknown constructor " <> unName n)
    Just ci -> do
      (subs, bs) <- unzip <$> traverse (patCore env) ps
      pure (CPCon (ciTag ci) (ciMulti ci) subs, concat bs)
  PTuple _ ps -> do
    (subs, bs) <- unzip <$> traverse (patCore env) ps
    pure (CPCon 0 False subs, concat bs)
  PList _ ps -> do
    (subs, bs) <- unzip <$> traverse (patCore env) ps
    pure (foldr (\p rest -> CPCon 1 True [p, rest]) (CPCon 0 True []) subs, concat bs)
  PRecord{}  -> failWith "unresolved record pattern"
  POpSeq _ _ -> failWith "unresolved pattern operator sequence"

litPat :: Literal -> CPat
litPat = \case
  LInt n    -> CPInt (fromInteger n)
  LChar c   -> CPInt (fromIntegral (C.ord c))
  LString t -> CPStr (encodeUtf8 t)

-- * Expressions

expr :: Env -> Expr -> M Core
expr env = \case
  EVar _ n       -> app env (EVar noSpan n) []
  ECon _ n       -> app env (ECon noSpan n) []
  ELit _ l       -> pure (lit l)
  e@(EApp {})    -> let (h, args) = spine e [] in app env h args
  ELam _ ps b    -> lam env ps b
  ELet _ ds b    -> bindDecls env ds (\env' -> expr env' b)
  EIf _ c t e    -> CIf <$> expr env c <*> expr env t <*> expr env e
  ECase _ s alts -> do
    sc <- expr env s
    v  <- fresh
    arms <- for alts $ \(CaseAlt _ p rhs) -> do
      (cp, bs) <- patCore env p
      body     <- rhsCore (extend bs env) rhs
      pure (CMatch v cp body)
    pure (CLet v sc (foldr alt (CError "non-exhaustive patterns in case") arms))
  ETuple _ es    -> CCon 0 <$> traverse (expr env) es
  EList _ es     -> foldr (\x rest -> (\x' r -> CCon 1 [x', r]) <$> expr env x <*> rest)
                          (pure (CCon 0 [])) es
  EAnn _ e _     -> expr env e
  ENeg _ e       -> (\x -> CPrim PNeg [x]) <$> expr env e
  EOp _ n l r    -> app env (opHead n) [l, r]
  ERecord{}      -> failWith "unresolved record"
  ELamCase{}     -> failWith "unresolved \\case"
  EField{}       -> failWith "unresolved access to a field"
  EUpdate{}      -> failWith "unresolved record update"
  EDo{}          -> failWith "unresolved do block"
  EOpSeq _ _     -> failWith "unresolved operator sequence"
  where
    opHead n = if isConName n then ECon noSpan n else EVar noSpan n

spine :: Expr -> [Expr] -> (Expr, [Expr])
spine = \case
  EApp _ f x -> \acc -> spine f (x : acc)
  h          -> (h,)

lit :: Literal -> Core
lit = \case
  LInt n    -> CInt (fromInteger n)
  LChar c   -> CInt (fromIntegral (C.ord c))
  LString t -> CStr (encodeUtf8 t)

lam :: Env -> [Pat] -> Expr -> M Core
lam env ps b = do
  params <- traverse (const fresh) ps
  (pats, bs) <- unzip <$> traverse (patCore env) ps
  body <- expr (extend (concat bs) env) b
  pure $ CLam params $
    alt (foldr (\(v, p) k -> CMatch v p k) body (zip params pats))
        (CError "non-exhaustive patterns in lambda")

-- | An application of a head to arguments.
app :: Env -> Expr -> [Expr] -> M Core
app env h args = case h of
  ECon _ n -> case Map.lookup n (eCons env) of
    Nothing -> failWith ("unknown constructor " <> unName n)
    Just ci -> do
      as <- traverse (expr env) args
      applyArity (ciArity ci) as (CCon (ciTag ci))
  EVar _ n -> case resolve n of
    Nothing -> failWith ("unbound variable " <> unName n)
    Just (HGlobal g)
      | g `Set.member` eSpecial env, [l, r] <- args -> special g l r
    Just hd -> do
      as <- traverse (expr env) args
      case hd of
        HLocal i    -> pure (mkApp (CLocal i) as)
        HGlobal g   -> pure (mkApp (CGlobal (globalText g)) as)
        HPrim p k   -> applyArity k as (CPrim p)
        HIdentity   -> case as of
          []       -> do i <- fresh; pure (CLam [i] (CLocal i))
          (a : as') -> pure (mkApp a as')
  other -> do
    f  <- expr env other
    as <- traverse (expr env) args
    pure (mkApp f as)
  where
    resolve n = case Map.lookup n (eLocals env) of
      Just i  -> Just (HLocal i)
      Nothing
        | n `Set.member` eGlobals env -> Just (HGlobal n)
        | otherwise -> case Map.lookup n primTable of
            Just (Just p, k) -> Just (HPrim p k)
            Just (Nothing, _) -> Just HIdentity
            Nothing -> Nothing
    special g l r = do
      l' <- expr env l
      r' <- expr env r
      pure $ if unName g == "&&"
        then CIf l' r' (CCon 0 [])
        else CIf l' (CCon 1 []) r'

mkApp :: Core -> [Core] -> Core
mkApp f [] = f
mkApp (CApp f as) bs = CApp f (as <> bs)
mkApp f as = CApp f as

-- | Build a saturated constructor or primitive application, eta-expanding
-- when there are too few arguments and applying the result to the rest when
-- there are too many.
applyArity :: Int -> [Core] -> ([Core] -> Core) -> M Core
applyArity k args build
  | length args >= k = let (now, later) = splitAt k args
                       in pure (mkApp (build now) later)
  | otherwise = do
      shared <- for args $ \a ->
        if atomic a then pure (Nothing, a)
                    else (\i -> (Just (i, a), CLocal i)) <$> fresh
      params <- traverse (const fresh) [1 .. k - length args]
      let lamE = CLam params (build (map snd shared <> map CLocal params))
      pure (foldr (\(i, a) acc -> CLet i a acc) lamE (mapMaybe fst shared))
  where
    atomic = \case
      CLocal _ -> True; CGlobal _ -> True; CInt _ -> True; CStr _ -> True
      _        -> False
