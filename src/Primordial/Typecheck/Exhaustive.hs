{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Exhaustiveness checking.
--
-- The language requires all case analysis to be exhaustive: @case@
-- expressions, multi-clause functions, lambda patterns and guards. A match
-- that can fall off the end is an error, not a warning.
--
-- This is a separate pass over the (fixity-resolved) syntax. It is purely
-- syntactic: it needs the constructors of each data type, but not the types
-- of expressions, so it should run after type checking (on a program whose
-- patterns are known to fit their scrutinees) and then cannot be confused.
--
-- The check is the usual pattern-matrix algorithm (Maranget, "Warnings for
-- pattern matching"): it looks for a value that no row matches, and shows
-- one in the error message.
--
-- Guards: an equation or alternative whose guards don't end in a catch-all
-- may fall through, so it doesn't count as covering anything. The catch-alls
-- are @otherwise@ and @True@. (No attempt is made to prove that guards cover
-- everything, as in @| x < 0 ... | x >= 0 ...@; write @otherwise@.)
--
-- "Primordial.Typecheck.NewConstructors" notices when a catch-all takes in more
-- constructors than it did in the version before.
module Primordial.Typecheck.Exhaustive
  ( ExhaustiveError(..)
  , checkExhaustive
  , renderExhaustiveErrors
    -- * For other checks of patterns
  , ConEnv
  , SPat(..)
  , conEnvOf
  , siblingsOf
  , simplify
  , specialise
  ) where

import Primordial.Prelude

import qualified Data.Map.Strict as Map
import qualified Data.Text       as T

import Primordial.Syntax.AST
import Primordial.Syntax.Builtins ( builtinDataDecls )
import Primordial.Syntax.Files    ( Files
                                  , renderError
                                  )

data ExhaustiveError = ExhaustiveError Span Text
  deriving (Eq, Show)

-- | One error per entry, like a compiler: @file:line:col: error:@.
renderExhaustiveErrors :: Files -> [ExhaustiveError] -> Text
renderExhaustiveErrors files = T.concat . map (\(ExhaustiveError s msg) -> renderError files s msg)

-- | The matches in a module that don't cover every case, in source order, given
-- the name that @otherwise@ has in it.
checkExhaustive :: Name -> Module -> [ExhaustiveError]
checkExhaustive otherwiseName (Module _ _ ds) =
  sortOn (\(ExhaustiveError s _) -> spanStart s) (concatMap (checkDecl env) ds)
  where
    env = Env otherwiseName (Map.union (conEnvOf ds) (conEnvOf builtinDataDecls))

-- * Constructors

-- | For each constructor: its arity and all the constructors of its type, with
-- their arities.
type ConEnv = Map Name (Int, [(Name, Int)])

data Env = Env
  { envOtherwise :: Name
  , envCons      :: ConEnv
  }

conEnvOf :: [Decl] -> ConEnv
conEnvOf ds = Map.fromList
  [ (c, (length ts, siblings))
  | DData _ _ _ cds _ <- ds
  , let siblings = [ (n, length fs) | ConDecl _ n _ fs <- cds ]
  , ConDecl _ c _ ts <- cds
  ]

-- | All the constructors of the type a constructor belongs to. Tuples have
-- one; an unknown constructor (the scope check would have reported it) is
-- taken to be alone.
siblingsOf :: ConEnv -> Name -> Int -> [(Name, Int)]
siblingsOf env c k = case Map.lookup c env of
  Just (_, sibs) -> sibs
  Nothing        -> [(c, k)]

-- * Simplified patterns

-- | A pattern with the sugar removed: tuples and lists are constructors.
data SPat
  = SWild
  | SCon Name [SPat]
  | SLit Literal
  deriving (Eq, Show)

simplify :: Pat -> SPat
simplify = \case
  PVar _ _    -> SWild
  PWild _     -> SWild
  PAs _ _ p   -> simplify p
  PLit _ l    -> SLit l
  PCon _ n ps -> SCon n (map simplify ps)
  PTuple _ ps -> SCon (tupleName (length ps)) (map simplify ps)
  PList _ ps  -> foldr (\p rest -> SCon (Name "::") [simplify p, rest]) (SCon (Name "[]") []) ps
  -- Earlier passes have replaced these.
  PRecord{}   -> SWild
  POpSeq _ _  -> SWild

tupleName :: Int -> Name
tupleName n = Name ("(" <> T.replicate (max 0 (n - 1)) "," <> ")")

isTuple :: Name -> Bool
isTuple n = "(" `T.isPrefixOf` unName n

-- * The algorithm

-- | A value, of @n@ columns, that no row of the matrix matches, if there is
-- one.
uncovered :: ConEnv -> Int -> [[SPat]] -> Maybe [SPat]
uncovered _ 0 rows = if null rows then Just [] else Nothing
uncovered env n rows =
  case complete of
    Just sigs -> asum [ viaConstructor c k | (c, k) <- sigs ]
    Nothing   -> do
      rest <- uncovered env (n - 1) [ r | SWild : r <- rows ]
      pure (missingHead : rest)
  where
    used = ordNub [ c | SCon c _ : _ <- rows ]
    -- The constructors of the first column's type, if the column mentions
    -- all of them (or the type has only one).
    complete = case used of
      c : _ | all (`elem` used) (map fst sibs) -> Just sibs
        where sibs = siblingsOf env c (arityIn c)
      _ -> Nothing
    arityIn c = headDef 0 [ length ps | SCon c' ps : _ <- rows, c' == c ]
    viaConstructor c k = do
      found <- uncovered env (k + n - 1) (mapMaybe (specialise c k) rows)
      let (args, rest) = splitAt k found
      pure (SCon c args : rest)
    -- A value of the first column's type that no row's first pattern covers.
    missingHead = case used of
      c : _ | (m, k) : _ <- [ s | s <- siblingsOf env c (arityIn c), fst s `notElem` used ] ->
                SCon m (replicate k SWild)
      _ -> SWild

-- | The row's patterns after the first, if the row's first pattern matches
-- constructor @c@ (of arity @k@): its arguments come first.
specialise :: Name -> Int -> [SPat] -> Maybe [SPat]
specialise c k = \case
  SCon c' ps : rest | c' == c   -> Just (ps <> rest)
                    | otherwise -> Nothing
  SWild : rest                  -> Just (replicate k SWild <> rest)
  SLit _ : _                    -> Nothing
  []                            -> Nothing

-- * Rendering a witness

-- | Show a pattern; with @atomic@, in a form that can be an argument.
showPat :: Bool -> SPat -> Text
showPat atomic = \case
  SWild                    -> "_"
  SLit (LInt i)            -> show i
  SLit (LChar c)           -> show c
  SLit (LString str)       -> show str
  SCon (Name "[]") []      -> "[]"
  SCon (Name "::") [x, xs] -> parensIf atomic (showPat True x <> " :: " <> showPat False xs)
  SCon c ps
    | isTuple c -> "(" <> T.intercalate ", " (map (showPat False) ps) <> ")"
    | null ps   -> unName c
    | otherwise -> parensIf atomic (T.unwords (unName c : map (showPat True) ps))
  where
    parensIf b str = if b then "(" <> str <> ")" else str

-- * Finding the matches

-- | Check one match: rows of patterns (one row per equation or alternative
-- whose guards can't fall through) against the number of columns.
checkMatch :: Env -> Span -> Text -> Int -> [[Pat]] -> Bool -> [ExhaustiveError]
checkMatch env sp what n rows guardedAway =
  case uncovered (envCons env) n (map (map simplify) rows) of
    Nothing -> []
    Just w  ->
      [ ExhaustiveError sp $
          -- The name of a method in an instance can have the prelude's name in it.
          "non-exhaustive patterns in " <> T.replace (preludeModule <> ".") "" what
            <> (if n == 0 then "" else ": not matched: " <> T.unwords (map (showPat (n > 1)) w))
            <> (if guardedAway
                  then "\n  (an equation with guards only counts if its last guard is 'otherwise')"
                  else "")
      ]

-- | Whether a right-hand side always produces a result once its patterns
-- matched.
total :: Env -> Rhs -> Bool
total env (Rhs _ body _) = case body of
  Unguarded _ -> True
  Guarded gs  -> any (\(Guard _ c _) -> catchAll c) gs
  where
    catchAll = \case
      EVar _ n             -> n == envOtherwise env
      ECon _ (Name "True") -> True
      _                    -> False

checkDecl :: Env -> Decl -> [ExhaustiveError]
checkDecl env = \case
  DFun sp n clauses ->
    let n'   = case clauses of
          Clause _ ps _ : _ -> length ps
          []                -> 0
        live = [ ps | Clause _ ps r <- clauses, total env r ]
        what = "'" <> unName n <> "'"
    in checkMatch env sp what n' live (length live /= length clauses)
         <> concat [ checkRhs env r | Clause _ _ r <- clauses ]
  _ -> []

checkRhs :: Env -> Rhs -> [ExhaustiveError]
checkRhs env (Rhs _ body ws) =
  concatMap (checkDecl env) ws <> case body of
    Unguarded e -> checkExpr env e
    Guarded gs  -> concat [ checkExpr env c <> checkExpr env e | Guard _ c e <- gs ]

checkExpr :: Env -> Expr -> [ExhaustiveError]
checkExpr env = go
  where
    go = \case
      EVar _ _      -> []
      ECon _ _      -> []
      ELit _ _      -> []
      EApp _ f x    -> go f <> go x
      ERecord _ _ fs -> concatMap (foldMap go) fs
      EField _ e _ _ -> go e
      EUpdate _ e fs _ -> go e <> concatMap (foldMap go) fs
      ELam sp ps b
        | isBindLambda sp ps -> map ofBind (checkMatch env sp "a '<-' of a do block" 1 [ps] False) <> go b
        | otherwise          -> checkMatch env sp "lambda" (length ps) [ps] False <> go b
      ELet _ ds b   -> concatMap (checkDecl env) ds <> go b
      EIf _ c t e   -> go c <> go t <> go e
      -- Name resolution has replaced these.
      ELamCase sp as -> alternatives sp as
      ECase sp e as -> go e <> alternatives sp as
      -- The type checker has replaced these; this is for modules that it hasn't seen.
      EDo _ ss      -> go (desugarDo (\s x k -> ETuple s [x, k]) ss)
      ETuple _ es   -> concatMap go es
      EList _ es    -> concatMap go es
      EAnn _ e _    -> go e
      ENeg _ e      -> go e
      EOp _ _ l r   -> go l <> go r
      EOpSeq _ _    -> []
    alternatives sp as =
      let live = [ [p] | CaseAlt _ p r <- as, total env r ]
      in checkMatch env sp "case expression" 1 live (length live /= length as)
           <> concat [ checkRhs env r | CaseAlt _ _ r <- as ]
    ofBind (ExhaustiveError sp msg) = ExhaustiveError sp $
      msg <> "\n  (give the result a name, and use 'case' to tell its forms apart)"
