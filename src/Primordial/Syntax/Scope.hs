{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedLabels  #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Scope and well-formedness checking of a fixity-resolved module.
--
-- This pass doesn't change the tree. It finds what the type checker would
-- otherwise have to cope with, and reports all of it at once:
--
-- * names that aren't in scope: variables, operators, data constructors,
--   types and type variables;
-- * names bound twice in one scope: types, data constructors, definitions
--   (equations for one name that aren't adjacent), type signatures, and
--   variables of one pattern group;
-- * equations of one function with different numbers of arguments;
-- * type signatures without a binding;
-- * constructor patterns with the wrong number of arguments;
-- * integers that are too large for an @Int@;
-- * cyclic type synonyms.
--
-- Scoping follows Haskell: top-level declarations scope over the whole
-- module, @let@ and @where@ bindings are recursive, @where@ bindings scope
-- over all the guards of their equation, and inner bindings shadow outer
-- ones. (Which of several top-level definitions a name stands for has been
-- decided by "Primordial.Syntax.Resolve".)
module Primordial.Syntax.Scope
  ( Scope(..)
  , ScopeError(..)
  , builtinScope
  , checkModule
  , errorSpan
  , renderScopeErrors
  , scopeMessage
  ) where

import Primordial.Prelude

import Control.Lens ( (%~)
                    , (^.)
                    )

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set
import qualified Data.Text       as T

import Primordial.Syntax.AST
import Primordial.Syntax.Builtins ( builtinDataDecls
                                  , builtinPrimTypes
                                  , builtinSigs
                                  )
import Primordial.Syntax.Files ( Files
                              , renderError
                              , showLine
                              )
import Primordial.Syntax.Deps ( components
                              , declBinders
                              , patBinders
                             , typeCons
                              )

-- | What is in scope: value names (variables and operators), data
-- constructors with their number of fields, and types.
data Scope = Scope
  { valueNames :: Set Name
  , conArities :: Map Name Int
  , typeNames  :: Set Name
  } deriving (Eq, Generic, Show)

-- | The names every program can use without defining them: see
-- "Primordial.Syntax.Builtins", which also gives their types.
builtinScope :: Scope
builtinScope = Scope
  { valueNames = Set.fromList (map fst builtinSigs)
  , conArities = Map.fromList
      [ (n, length ts) | DData _ _ _ condecls _ <- builtinDataDecls, ConDecl _ n _ ts <- condecls ]
  , typeNames  = Set.fromList $
      builtinPrimTypes <> [ n | DData _ n _ _ _ <- builtinDataDecls ]
  }

data ScopeError
  = ScopeError Span Text
  | Repeated Span Text Pos  -- ^ and where it was the first time
  deriving (Eq, Show)

errorSpan :: ScopeError -> Span
errorSpan = \case
  ScopeError s _ -> s
  Repeated s _ _ -> s

scopeMessage :: Files -> ScopeError -> Text
scopeMessage files = \case
  ScopeError _ msg     -> msg
  Repeated _ msg first' -> msg <> " (first at " <> showLine files first' <> ")"

-- | Check a module, given the scope of what it imports or of the built-ins.
-- Errors come back in source order.
checkModule :: Scope -> Module -> [ScopeError]
checkModule builtin (Module _ _ ds) = sortOn (spanStart . errorSpan) . concat $
  [ dupErrors "multiple declarations of type" typeDecls
  , dupErrors "multiple declarations of data constructor"
      [ (s, n) | DData _ _ _ condecls _ <- ds, ConDecl s n _ _ <- condecls ]
  , concatMap (checkTypeDecl scope) ds
  , concatMap (checkClassDecl scope) ds
  , dupErrors "multiple definitions of" (sortOn (spanStart . fst) (methods <> [ d | d@(_, n) <- declBinders ds, n `elem` map snd methods ]))
  , synonymCycles ds
  , checkDecls scope ds
  ]
  where
    methods = [ (s, m) | DClass _ _ _ _ body <- ds, DSig s ms _ <- body, m <- ms ]
    typeDecls =
      [ (s, n) | DData s n _ _ _ <- ds ] <> [ (s, n) | DClass s _ n _ _ <- ds ] <> [ (s, n) | DType s n _ _ <- ds ]
    scope = builtin
      & #typeNames  %~ Set.union (Set.fromList (map snd typeDecls))
      & #conArities %~ Map.union (Map.fromList
          [ (n, length ts) | DData _ _ _ condecls _ <- ds, ConDecl _ n _ ts <- condecls ])
      & bindValues (map snd (declBinders ds) <> map snd methods)

-- | One error per line of output, like a compiler: @file:line:col: error:@.
renderScopeErrors :: Files -> [ScopeError] -> Text
renderScopeErrors files = T.concat . map (\e -> renderError files (errorSpan e) (scopeMessage files e))

-- * Declarations

-- | @data@ and @type@ declarations: their types may only mention types in
-- scope and the declaration's own type variables.
checkTypeDecl :: Scope -> Decl -> [ScopeError]
checkTypeDecl scope = \case
  DData s _ ps condecls cls -> let vs = map paramName ps in
    distinctVars s vs
      <> concat [ checkType scope (Just (Set.fromList vs)) t | ConDecl _ _ _ ts <- condecls, t <- ts ]
      <> concat [ dupErrors "multiple declarations of field" (map ((,) s') fs) | ConDecl s' _ fs _ <- condecls ]
      <> [ ScopeError s' "only a type with one constructor can have names for its fields"
         | length condecls > 1, ConDecl s' _ (_ : _) _ <- condecls ]
      <> concat [ classInScope scope s' c | (s', c) <- cls ]
  DType s _ ps t -> let vs = map paramName ps in
    distinctVars s vs <> checkType scope (Just (Set.fromList vs)) t
  _ -> []

-- | Classes and instances. Whether an instance has the right methods is up to the type
-- checker, which knows the classes of all modules.
checkClassDecl :: Scope -> Decl -> [ScopeError]
checkClassDecl scope = \case
  DClass s ctx n v body ->
    concatMap (checkPred scope (Just (Set.singleton v))) ctx
      <> [ ScopeError s' ("the constraints of a class are about its variable '" <> unName v <> "'")
         | Pred s' _ t <- ctx, not (isVar v t) ]
      <> onlyFunctions "a class" [ d | d <- body, not (isSig d) ]
      <> concat [ checkType scope Nothing t | DSig _ _ t <- body ]
      <> [ ScopeError s' ("the type of a method has to mention '" <> unName v <> "'") | DSig s' _ t <- body, v `notElem` typeVars t ]
      <> [ ScopeError s' ("'" <> unName m <> "' has no signature in the class '" <> unName n <> "'")
         | DFun s' m _ <- body, m `notElem` [ m' | DSig _ ms _ <- body, m' <- ms ] ]
      <> [ ScopeError s ("the class '" <> unName n <> "' has no methods and no superclasses") | null body, null ctx ]
      <> bodies body
  DInstance s _ ctx c t body ->
    classInScope scope s c
      <> checkType scope Nothing t
      <> concatMap (checkPred scope (Just (Set.fromList (typeVars t)))) ctx
      <> onlyFunctions "an instance" body
      <> bodies body
  _ -> []
  where
    isVar v = \case
      TVar _ v' -> v == v'
      _         -> False
    isSig = \case
      DSig{} -> True
      _      -> False
    onlyFunctions what ds =
      [ ScopeError (declSpan d) (what <> " can't contain this") | d <- ds, null (declBinders [d]) ]
    bodies ds = dupErrors "multiple definitions of" (declBinders ds)
      <> concat [ checkFunction scope n clauses | DFun _ n clauses <- ds ]

classInScope :: Scope -> Span -> Name -> [ScopeError]
classInScope scope s c =
  [ ScopeError s ("class not in scope: '" <> unName c <> "'") | missing c (`Set.member` (scope ^. #typeNames)) ]

checkPred :: Scope -> Maybe (Set Name) -> Pred -> [ScopeError]
checkPred scope vars (Pred s c t) = classInScope scope s c <> checkType scope vars t

distinctVars :: Span -> [Name] -> [ScopeError]
distinctVars s vs =
  [ ScopeError s ("type variable '" <> unName v <> "' is bound more than once")
  | v <- ordNub (dups vs)
  ]
  where
    dups xs = [ x | (x, k) <- Map.toList (Map.fromListWith (+) [ (x, 1 :: Int) | x <- xs ]), k > 1 ]

-- | Type synonyms can't (directly or indirectly) refer to themselves. If there are several
-- with the same name, which is an error of its own, only the first counts.
synonymCycles :: [Decl] -> [ScopeError]
synonymCycles ds = concat [ cycleError grp | (grp, True) <- components nodes ]
  where
    synonyms = Map.fromListWith (\_ earlier -> earlier) [ (n, (s, t)) | DType s n _ t <- ds ]
    nodes    =
      [ ((s, n), n, filter (`Map.member` synonyms) (typeCons t))
      | (n, (s, t)) <- Map.toList synonyms
      ]
    cycleError grp = case sortOn (spanStart . fst) grp of
      []              -> []
      sorted@((s, _) : _) ->
        [ ScopeError s . ("cyclic type synonym declarations: " <>) . T.intercalate ", " $
            [ "'" <> unName n <> "'" | (_, n) <- sorted ]
        ]

-- | Check a block of declarations (a module, or a @let@ or @where@ block)
-- whose binders are already in scope.
checkDecls :: Scope -> [Decl] -> [ScopeError]
checkDecls scope ds = concat
  [ dupErrors "multiple definitions of" (declBinders ds)
  , dupErrors "multiple type signatures for" sigNames
  , [ ScopeError s ("type signature for '" <> unName n <> "' lacks an accompanying binding")
    | (s, n) <- sigNames
    , n `Set.notMember` bound
    ]
  , concat [ checkFunction scope n clauses | DFun _ n clauses <- ds ]
  , concat [ checkType scope Nothing t | DSig _ _ t <- ds ]
  ]
  where
    sigNames = [ (s, n) | DSig s ns _ <- ds, n <- ns ]
    bound    = Set.fromList (map snd (declBinders ds))

-- | All the equations of a function take the same number of arguments.
checkFunction :: Scope -> Name -> [Clause] -> [ScopeError]
checkFunction scope n clauses = arityErrors <> concatMap (checkClause scope) clauses
  where
    arityErrors = case [ (s, length ps) | Clause s ps _ <- clauses ] of
      []              -> []
      (_, k) : others ->
        take 1
          [ ScopeError s ("equations for '" <> unName n <> "' have different numbers of arguments")
          | (s, k') <- others
          , k' /= k
          ]

checkClause :: Scope -> Clause -> [ScopeError]
checkClause scope (Clause _ ps r) =
  checkPats scope ps <> checkRhs (bindPats ps scope) r

-- | A right-hand side's @where@ bindings scope over all its guards and bodies.
checkRhs :: Scope -> Rhs -> [ScopeError]
checkRhs scope (Rhs _ body ws) =
  checkDecls scope' ws <> case body of
    Unguarded e -> checkExpr scope' e
    Guarded gs  -> concat [ checkExpr scope' c <> checkExpr scope' e | Guard _ c e <- gs ]
  where
    scope' = bindValues (map snd (declBinders ws)) scope

-- * Expressions

checkExpr :: Scope -> Expr -> [ScopeError]
checkExpr scope = go
  where
    go = \case
      EVar s n       -> variable s n
      ECon s n       -> constructor s n
      ELit s l       -> literal s l
      EApp _ f x     -> go f <> go x
      ERecord s n fs -> constructor s n <> concatMap (foldMap go) fs
      EField _ e _ _ -> go e
      EUpdate _ e fs _ -> go e <> concatMap (foldMap go) fs
      ELam _ ps b    -> checkPats scope ps <> checkExpr (bindPats ps scope) b
      ELet _ ds b    ->
        let scope' = bindValues (map snd (declBinders ds)) scope
        in checkDecls scope' ds <> checkExpr scope' b
      EIf _ c t e    -> go c <> go t <> go e
      ELamCase _ as  -> concatMap alternative as
      ECase _ e as   -> go e <> concatMap alternative as
      EDo _ ss       -> statements scope ss
      ETuple _ es    -> concatMap go es
      EList _ es     -> concatMap go es
      EAnn _ e t     -> go e <> checkType scope Nothing t
      -- The smallest Int is the negation of a number that is too large by itself.
      ENeg _ (ELit _ (LInt n)) | negate n == toInteger (minBound :: Int64) -> []
      ENeg _ e       -> go e
      EOp s n l r    -> operator s n <> go l <> go r
      EOpSeq _ _     -> unresolved "operator sequence"
    -- What a statement binds is in scope after it.
    statements sc = \case
      []                 -> []
      SExpr _ e : rest   -> checkExpr sc e <> statements sc rest
      SBind _ p e : rest -> checkExpr sc e <> checkPats sc [p] <> statements (bindPats [p] sc) rest
      SLet _ ds : rest   -> let sc' = bindValues (map snd (declBinders ds)) sc
                            in checkDecls sc' ds <> statements sc' rest
    alternative (CaseAlt _ p r) =
      checkPats scope [p] <> checkRhs (bindPats [p] scope) r
    operator s n
      | isConName n = constructor s n
      | otherwise   = variable s n
    variable s n =
      [ ScopeError s (what <> " not in scope: '" <> unName n <> "'")
      | missing n (`Set.member` (scope ^. #valueNames))
      ]
      where
        what | isOperatorName n = "operator"
             | otherwise        = "variable"
    constructor s n =
      [ ScopeError s ("data constructor not in scope: '" <> unName n <> "'")
      | missing n (`Map.member` (scope ^. #conArities))
      ]

literal :: Span -> Literal -> [ScopeError]
literal s = \case
  LInt n | n > toInteger (maxBound :: Int64) ->
    [ScopeError s ("this number is too large for an Int, which goes up to " <> show (maxBound :: Int64))]
  _ -> []

-- * Patterns

-- | Constructors exist and are applied to the right number of arguments, and
-- no variable is bound twice by the patterns of one clause, lambda or
-- alternative.
checkPats :: Scope -> [Pat] -> [ScopeError]
checkPats scope ps =
  concatMap go ps <> dupErrors "conflicting definitions of" (concatMap patBinders ps)
  where
    go = \case
      PVar _ _     -> []
      PWild _      -> []
      PAs _ _ p    -> go p
      PLit s l     -> literal s l
      PCon s n qs  -> constructor s n (length qs) <> concatMap go qs
      PRecord s n fs ->
        [ ScopeError s ("data constructor not in scope: '" <> unName n <> "'")
        | missing n (`Map.member` (scope ^. #conArities)) ] <> concatMap (foldMap go) fs
      PTuple _ qs  -> concatMap go qs
      PList _ qs   -> concatMap go qs
      POpSeq _ _   -> unresolved "pattern operator sequence"
    constructor s n k = case Map.lookup n (scope ^. #conArities) of
      Nothing -> [ ScopeError s ("data constructor not in scope: '" <> unName n <> "'") | missing n (const False) ]
      Just a
        | a /= k    ->
            [ ScopeError s ("constructor '" <> unName n <> "' should have "
                <> arguments a <> ", but has " <> show k) ]
        | otherwise -> []
    arguments :: Int -> Text
    arguments a = show a <> (if a == 1 then " argument" else " arguments")

-- * Types

-- | Types mentioned are in scope. Type variables are checked against the
-- given set, or, with 'Nothing', are implicitly quantified and always fine
-- (signatures and annotations).
checkType :: Scope -> Maybe (Set Name) -> Type -> [ScopeError]
checkType scope tvars = go
  where
    go = \case
      TVar s n ->
        [ ScopeError s ("type variable not in scope: '" <> unName n <> "'")
        | Just vs <- [tvars]
        , n `Set.notMember` vs
        ]
      TCon s n ->
        [ ScopeError s ("type not in scope: '" <> unName n <> "'")
        | missing n (`Set.member` (scope ^. #typeNames))
        ]
      TApp _ f x  -> go f <> go x
      TFun _ a b  -> go a <> go b
      TTuple _ ts -> concatMap go ts
      TList _ t   -> go t
      TRow _ ls r -> concatMap go (ls <> toList r)
      TQual _ ctx t -> concatMap (checkPred scope tvars) ctx <> go t

-- * Helpers

-- | Whether a name has to be reported as not being in scope. Name resolution has
-- reported the qualified names that it could not resolve, and knows why.
missing :: Name -> (Name -> Bool) -> Bool
missing n known = case n of
  Qualified _ _ -> False
  _             -> not (known n)

bindValues :: [Name] -> Scope -> Scope
bindValues ns scope = scope & #valueNames %~ Set.union (Set.fromList ns)

bindPats :: [Pat] -> Scope -> Scope
bindPats ps = bindValues (map snd (concatMap patBinders ps))

-- | An error for each name that already occurred earlier in the list.
dupErrors :: Text -> [(Span, Name)] -> [ScopeError]
dupErrors what = go Map.empty
  where
    go :: Map Name Pos -> [(Span, Name)] -> [ScopeError]
    go _ [] = []
    go seen ((s, n) : rest) = case Map.lookup n seen of
      Just earlier ->
        Repeated s (what <> " '" <> unName n <> "'") earlier
          : go seen rest
      Nothing -> go (Map.insert n (spanStart s) seen) rest

unresolved :: Text -> a
unresolved what =
  panic ("Primordial.Syntax.Scope: unresolved " <> what <> " (fixity resolution must run first)")
