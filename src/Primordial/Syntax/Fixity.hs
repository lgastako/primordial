{-# LANGUAGE LambdaCase           #-}
{-# LANGUAGE NoImplicitPrelude   #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Fixity resolution: turn the parser's flat operator sequences into trees,
-- using the Haskell 2010 report's algorithm (section 10.6), including its
-- rules for prefix negation.
--
-- Fixity declarations scope like bindings: top-level ones over the module,
-- @let@/@where@ ones over their block. Declaring an operator's fixity twice in
-- the same scope is an error. Operators with no declaration are @infixl 9@.
module Primordial.Syntax.Fixity
  ( FixityEnv
  , FixityError(..)
  , defaultFixities
  , resolveExpr
  , resolveModule
  , resolvePat
  ) where

import Primordial.Prelude

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set

import Primordial.Syntax.AST

type FixityEnv = Map Name OpFixity

-- | What an operand is the right-hand side of, for error messages.
data Context
  = AtStart
  | AfterNegate
  | AfterOperator Name

data FixityError = FixityError Span Text
  deriving (Eq, Show)

-- | Fixities of the built-in operators. The prelude declares those of its own.
defaultFixities :: FixityEnv
defaultFixities = Map.fromList . concat $
  [ ops AssocRight 9 ["."]
  , ops AssocLeft  7 ["*", "div", "mod"]
  , ops AssocLeft  6 ["+", "-"]
  , ops AssocRight 5 ["::", "++"]
  , ops AssocNone  4 ["==", "/=", "<", "<=", ">", ">="]
  , ops AssocRight 3 ["&&"]
  , ops AssocRight 2 ["||"]
  , ops AssocRight 0 ["$", "seq"]
  ]
  where
    ops assoc prec names = [ (Name n, OpFixity assoc prec) | n <- names ]

lookupFixity :: FixityEnv -> Name -> OpFixity
lookupFixity env n = Map.findWithDefault (OpFixity AssocLeft 9) n env

-- | Add the fixity declarations of a block, shadowing outer ones. An operator that
-- the block defines without declaring its fixity has nothing to do with an outer one
-- of that name, so it doesn't get its fixity either.
withDecls :: [Decl] -> FixityEnv -> Either FixityError FixityEnv
withDecls ds env = (`Map.union` (env `Map.withoutKeys` defined)) <$> foldlM declare Map.empty declared
  where
    declared = [ (s, n, f) | DFixity s f ns <- ds, n <- ns ]
    defined  = Set.fromList $
      [ n | DFun _ n _ <- ds ] <> [ c | DData _ _ _ cons _ <- ds, ConDecl _ c _ _ <- cons ]
      <> [ m | DClass _ _ _ _ body <- ds, DSig _ ms _ <- body, m <- ms ]
    declare m (s, n, f)
      | Map.member n m =
          Left (FixityError s ("multiple fixity declarations for '" <> unName n <> "'"))
      | otherwise = Right (Map.insert n f m)

-- | Given the fixities of the operators that the module imports.
resolveModule :: FixityEnv -> Module -> Either FixityError Module
resolveModule imported (Module header is ds) = do
  env <- withDecls ds imported
  Module header is <$> traverse (resolveDecl env) ds

resolveDecl :: FixityEnv -> Decl -> Either FixityError Decl
resolveDecl env = \case
  DFun s n clauses -> DFun s n <$> traverse (resolveClause env) clauses
  DClass s ctx c v ds -> DClass s ctx c v <$> traverse (resolveDecl env) ds
  DInstance s m ctx c t ds -> DInstance s m ctx c t <$> traverse (resolveDecl env) ds
  d                -> pure d

resolveClause :: FixityEnv -> Clause -> Either FixityError Clause
resolveClause env (Clause s ps r) =
  Clause s <$> traverse (resolvePat env) ps <*> resolveRhs env r

resolveRhs :: FixityEnv -> Rhs -> Either FixityError Rhs
resolveRhs env (Rhs s body ws) = do
  env' <- withDecls ws env
  body' <- case body of
    Unguarded e -> Unguarded <$> resolveExpr env' e
    Guarded gs  -> Guarded <$> traverse (resolveGuard env') gs
  ws' <- traverse (resolveDecl env') ws
  pure (Rhs s body' ws')
  where
    resolveGuard env' (Guard gs cond e) =
      Guard gs <$> resolveExpr env' cond <*> resolveExpr env' e

resolveExpr :: FixityEnv -> Expr -> Either FixityError Expr
resolveExpr env = go
  where
    go = \case
      e@EVar{}        -> pure e
      e@ECon{}        -> pure e
      e@ELit{}        -> pure e
      EApp s f x      -> EApp s <$> go f <*> go x
      ERecord s c fs  -> ERecord s c <$> traverse (traverse go) fs
      EField s e n cons -> (\e' -> EField s e' n cons) <$> go e
      EUpdate s e fs cons -> (\e' fs' -> EUpdate s e' fs' cons) <$> go e <*> traverse (traverse go) fs
      ELam s ps body  -> ELam s <$> traverse (resolvePat env) ps <*> go body
      ELet s ds body  -> do
        env' <- withDecls ds env
        ELet s <$> traverse (resolveDecl env') ds <*> resolveExpr env' body
      EIf s c t e     -> EIf s <$> go c <*> go t <*> go e
      ELamCase s alts -> ELamCase s <$> traverse resolveAlt alts
      ECase s e alts  -> ECase s <$> go e <*> traverse resolveAlt alts
      EDo s ss        -> EDo s <$> statements env ss
      ETuple s es     -> ETuple s <$> traverse go es
      EList s es      -> EList s <$> traverse go es
      EAnn s e t      -> EAnn s <$> go e <*> pure t
      ENeg s e        -> ENeg s <$> go e
      EOp s n l r     -> EOp s n <$> go l <*> go r
      EOpSeq _ items  -> do
        items' <- traverse (traverse go) items
        resolveOps env (\s n l r -> EOp s n l r) (Just ENeg) exprSpan items'
    statements env' = \case
      []                 -> pure []
      SExpr s e : rest   -> (:) <$> (SExpr s <$> resolveExpr env' e) <*> statements env' rest
      SBind s p e : rest -> (:) <$> (SBind s <$> resolvePat env' p <*> resolveExpr env' e) <*> statements env' rest
      SLet s ds : rest   -> do
        env'' <- withDecls ds env'
        (:) <$> (SLet s <$> traverse (resolveDecl env'') ds) <*> statements env'' rest
    resolveAlt (CaseAlt s p r) =
      CaseAlt s <$> resolvePat env p <*> resolveRhs env r

resolvePat :: FixityEnv -> Pat -> Either FixityError Pat
resolvePat env = go
  where
    go = \case
      PAs s n p      -> PAs s n <$> go p
      PCon s n ps    -> PCon s n <$> traverse go ps
      PRecord s n fs -> PRecord s n <$> traverse (traverse go) fs
      PTuple s ps    -> PTuple s <$> traverse go ps
      PList s ps     -> PList s <$> traverse go ps
      POpSeq _ items -> do
        items' <- traverse (traverse go) items
        resolveOps env (\s n l r -> PCon s n [l, r]) Nothing patSpan items'
      p              -> pure p

-- | The report's resolution algorithm over one flat sequence of operands,
-- operators and prefix negations.
resolveOps
  :: forall a.
     FixityEnv
  -> (Span -> Name -> a -> a -> a)  -- ^ build a binary operator node
  -> Maybe (Span -> a -> a)         -- ^ build a negation, if allowed
  -> (a -> Span)
  -> [OpItem a]
  -> Either FixityError a
resolveOps env mkOp mkNeg spanOf items = do
  (e, rest) <- parseNeg start items
  case rest of
    []    -> pure e
    i : _ -> Left (FixityError (itemSpan i) "internal error: unconsumed operator")
  where
    -- The context to the left: the operator we're the right operand of.
    start = (AtStart, OpFixity AssocNone (-1))

    parseNeg :: (Context, OpFixity) -> [OpItem a] -> Either FixityError (a, [OpItem a])
    parseNeg op1 = \case
      OpOperand e1 : rest -> parse1 op1 e1 rest
      OpNegate s : rest -> do
        neg <- maybe (Left (FixityError s "prefix '-' is not allowed in patterns")) pure mkNeg
        let OpFixity _ p1 = snd op1
        unless (p1 < 6) . Left . FixityError s $
          "prefix '-' cannot follow " <> describe (fst op1)
            <> " without parentheses"
        (r, rest') <- parseNeg (AfterNegate, OpFixity AssocLeft 6) rest
        parse1 op1 (neg (joinSpan s (spanOf r)) r) rest'
      i : _ -> Left (FixityError (itemSpan i) "internal error: expected an operand")
      []    -> Left (FixityError noSpan "internal error: empty operator sequence")

    parse1 :: (Context, OpFixity) -> a -> [OpItem a] -> Either FixityError (a, [OpItem a])
    parse1 op1@(n1, OpFixity a1 p1) e1 = \case
      [] -> pure (e1, [])
      toks@(OpOperator s2 n2 : rest)
        | p1 == p2 && (a1 /= a2 || a1 == AssocNone) ->
            Left . FixityError s2 $
              "cannot mix " <> describe n1 <> " and " <> describe (AfterOperator n2)
                <> " without parentheses: they have the same precedence ("
                <> show p2 <> ") but are not both left- or both right-associative"
        | p1 > p2 || (p1 == p2 && a1 == AssocLeft) ->
            pure (e1, toks)
        | otherwise -> do
            (r, rest') <- parseNeg (AfterOperator n2, f2) rest
            parse1 op1 (mkOp (joinSpan (spanOf e1) (spanOf r)) n2 e1 r) rest'
        where
          f2@(OpFixity a2 p2) = lookupFixity env n2
      i : _ -> Left (FixityError (itemSpan i) "internal error: expected an operator")

    itemSpan = \case
      OpOperand e     -> spanOf e
      OpOperator s _  -> s
      OpNegate s      -> s

    describe = \case
      AtStart                -> "the start of the expression"
      AfterNegate            -> "prefix '-'"
      AfterOperator t -> "'" <> writtenName t <> "'"
