{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications  #-}

-- 'types' goes through all of the syntax tree's types.
{-# OPTIONS_GHC -freduction-depth=1000 #-}

-- | The methods of derived instances, as if they had been written in the program (with
-- resolved names).
module Primordial.Typecheck.Deriving
  ( derivable
  , derivedMethods
  , tidySpan
  ) where

import Primordial.Prelude

import Control.Lens                ( traverseOf )
import Data.Generics.Product.Types ( types )

import Primordial.Syntax.AST

-- | The classes that can be derived.
derivable :: [Name]
derivable = map (Global preludeModule) [ "Eq", "Ord", "Show" ]

-- | The methods of a class for a type with these constructors. All of it is where the class
-- is named, but each node has a span of its own, because the type checker keeps what it
-- finds out by span. See 'tidySpan'.
derivedMethods :: Span -> Name -> [ConDecl] -> [Decl]
derivedMethods at cls cons = evalState (traverse (traverseOf (types @Span) (const number)) methods) (1 :: Int)
  where
    number  = state (\k -> (Span (spanStart at) (Pos (negate k) 0), k + 1))
    methods = case unName cls of
      "Eq"  -> [eqMethod cons]
      "Ord" -> [compareMethod cons]
      _     -> showMethods cons

-- | The spans of derived code are only good for telling things apart. This makes one to show.
tidySpan :: Span -> Span
tidySpan s@(Span start end)
  | posLine end < 0 = Span start start
  | otherwise       = s

eqMethod :: [ConDecl] -> Decl
eqMethod cons = fun "==" $
  [ [con c as, con c bs] |-> conj [ op "==" (var a) (var b) | (a, b) <- zip as bs ]
  | ConDecl _ c _ ts <- cons, let (as, bs) = (vars "a" ts, vars "b" ts) ]
  <> [ [wild, wild] |-> ECon noSpan (Name (if null cons then "True" else "False")) | length cons /= 1 ]
  where
    conj es' = case unsnoc es' of
      Nothing      -> ECon noSpan (Name "True")
      Just (es, e) -> foldr (op "&&") e es

-- | Constructors are in the order in which they are declared.
compareMethod :: [ConDecl] -> Decl
compareMethod cons = fun "compare" $
  [ [con c as, con c bs] |-> lexical (zip as bs)
  | ConDecl _ c _ ts@(_ : _) <- cons, let (as, bs) = (vars "a" ts, vars "b" ts) ]
  <> [ [PVar noSpan a, PVar noSpan b] |-> op "compare" (tag a) (tag b)
     | not single, not (null cons), let (a, b) = (Name "a", Name "b") ]
  <> [ [wild, wild] |-> equal | null cons ]
  where
    single = case cons of
      [ConDecl _ _ _ (_ : _)] -> True
      _                       -> False
    equal = ECon noSpan (Global preludeModule "EQ")
    lexical ps = case ps of
      []            -> equal
      [(a, b)]      -> op "compare" (var a) (var b)
      (a, b) : rest -> ECase noSpan (op "compare" (var a) (var b))
        [ CaseAlt noSpan (PCon noSpan (Global preludeModule "EQ") []) (rhs (lexical rest))
        , CaseAlt noSpan (PVar noSpan (Name "other")) (rhs (var (Name "other"))) ]
    tag x = ECase noSpan (var x)
      [ CaseAlt noSpan (con c (map (const (Name "_")) ts)) (rhs (ELit noSpan (LInt i)))
      | (i, ConDecl _ c _ ts) <- zip [0 ..] cons ]

-- | As it would be written in a program. In an argument, that needs parentheses if the
-- constructor has arguments, but not if it is a record.
showMethods :: [ConDecl] -> [Decl]
showMethods cons =
  fun "show" ([ [con c as] |-> joined (shown c fs as) | ConDecl _ c fs ts <- cons, let as = vars "a" ts ]
              <> [ [wild] |-> text "" | null cons ])
    : [ fun "showArg" [ [PVar noSpan x] |-> ECase noSpan (var x)
          ([ CaseAlt noSpan (con c (map (const (Name "_")) ts)) (rhs (call "show" (var x))) | ConDecl _ c fs ts <- cons, atomic fs ts ]
           <> [ CaseAlt noSpan wild (rhs (joined [text "(", call "show" (var x), text ")"])) ]) ]
      | not (and [ atomic fs ts | ConDecl _ _ fs ts <- cons ]), let x = Name "x" ]
  where
    atomic fs ts = null ts || not (null fs)
    shown c fs as
      | not (null fs)       = [text (unName c <> " { ")]
          <> intercalate [text ", "] [ [text (unName f <> " = "), call "show" (var a)] | (f, a) <- zip fs as ]
          <> [text " }"]
      | isOperatorName c    = intercalate [text (" " <> unName c <> " ")] [ [call "showArg" (var a)] | a <- as ]
      | otherwise           = text (unName c) : concat [ [text " ", call "showArg" (var a)] | a <- as ]
    joined es = case unsnoc es of
      Nothing         -> text ""
      Just (first', e) -> foldr (op "<>") e first'
    text = ELit noSpan . LString

-- * Making syntax

infix 1 |->

(|->) :: [Pat] -> Expr -> Clause
ps |-> e = Clause noSpan ps (rhs e)

fun :: Text -> [Clause] -> Decl
fun n = DFun noSpan (Name n)

rhs :: Expr -> Rhs
rhs e = Rhs noSpan (Unguarded e) []

wild :: Pat
wild = PWild noSpan

con :: Name -> [Name] -> Pat
con c vs = PCon noSpan c [ if v == Name "_" then wild else PVar noSpan v | v <- vs ]

vars :: Text -> [a] -> [Name]
vars prefix xs = [ Name (prefix <> show i) | (i, _) <- zip [1 :: Int ..] xs ]

var :: Name -> Expr
var = EVar noSpan

-- | A function of the prelude, applied.
call :: Text -> Expr -> Expr
call f = EApp noSpan (EVar noSpan (Global preludeModule f))

op :: Text -> Expr -> Expr -> Expr
op f a = EApp noSpan (call f a)
