{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The names every program can use without defining them, with their types.
--
-- Everything here should be something that can't be written in the language
-- itself. The names count as the prelude's (see "Primordial.Syntax.Resolve").
-- The table is written in surface syntax so that "Primordial.Syntax.Scope"
-- (which only needs the names) and the type checker (which needs the types)
-- both read the same source of truth and cannot drift apart.
--
-- Decisions baked in:
--
-- * @==@, @\/=@, @<@, @<=@, @>@ and @>=@ have the type @a -> a -> Bool@: a
--   structural comparison at every type. Programs never see these, because the prelude
--   defines the classes @Eq@ and @Ord@ with the same names. They are for modules that are
--   checked without a prelude.
-- * @++@ appends lists only. @String@ is a primitive type, not @[Char]@, so
--   there is no string concatenation yet.
module Primordial.Syntax.Builtins
  ( builtinDataDecls
  , builtinPrimTypes
  , builtinSigs
  , builtinValue
  , onlyForPrelude
  ) where

import Primordial.Prelude

import qualified Data.Text as T

import Primordial.Syntax.AST ( ConDecl( ConDecl )
                             , Decl( DData )
                             , Name( Global, Name )
                             , Type( TCon, TFun, TList, TVar )
                             , TypeParam( AnyParam )
                             , noSpan
                             , preludeModule
                             , unName
                             )

-- | Types with no definition in the language: @Int@ is i64.
builtinPrimTypes :: [Name]
builtinPrimTypes = map Name [ "Int", "Char", "String" ]

-- | Algebraic data types that are built in. The list type is spelled with its
-- own syntax: its type constructor is named @[]@ (which is also what
-- @[a]@ means), with the constructors @[]@ and @::@.
builtinDataDecls :: [Decl]
builtinDataDecls =
  [ DData noSpan (Name "Bool") []
      [ ConDecl noSpan (Name "False") [] []
      , ConDecl noSpan (Name "True") [] []
      ] []
  , DData noSpan (Name "[]") [AnyParam (Name "a")]
      [ ConDecl noSpan (Name "[]") [] []
      , ConDecl noSpan (Name "::") [] [var "a", TList noSpan (var "a")]
      ] []
  ]

-- | The built-in values and their types.
builtinSigs :: [(Name, Type)]
builtinSigs = map (\(n, t) -> (Name n, t)) $
  [ (op, int --> int --> int) | op <- [ "+", "-", "*", "div", "mod" ] ] <>
  [ ("negate", int --> int) ] <>
  [ (op, var "a" --> var "a" --> tBool) | op <- [ "==", "/=", "<", "<=", ">", ">=" ] ] <>
  [ (op, tBool --> tBool --> tBool) | op <- [ "&&", "||" ] ] <>
  [ ("not", tBool --> tBool)
  , ("otherwise", tBool)
  , ("++", tList (var "a") --> tList (var "a") --> tList (var "a"))
  , ( "."
    , (var "b" --> var "c") --> (var "a" --> var "b") --> var "a" --> var "c"
    )
  , ("$", (var "a" --> var "b") --> var "a" --> var "b")
    -- Evaluates its first argument (to its outermost constructor) before
    -- returning the second.
  , ("seq", var "a" --> var "b" --> var "b")
    -- Bit operations, characters and the primitive string operations. Strings
    -- are UTF-8 bytes; the prelude builds everything else on these.
  , ("ord", char --> int)
  , ("chr", int --> char)
  , ("primStrLen", str --> int)
  , ("primStrAt", str --> int --> int)
  , ("primStrFromList", tList int --> str)
  , ("primStrSlice", str --> int --> int --> str)
  , ("primStrAppend", str --> str --> str)
  ] <>
    -- Compare the structure of any values, looking into abstract types as well.
  [ (op, var "a" --> var "a" --> tBool) | op <- [ "primEq", "primNe", "primLt", "primLe", "primGt", "primGe" ] ] <>
  [ (op, int --> int --> int) | op <- [ "bitAnd", "bitOr", "shiftL", "shiftR" ] ]
  where
    int   = TCon noSpan (Name "Int")
    char  = TCon noSpan (Name "Char")
    str   = TCon noSpan (Name "String")
    tBool = TCon noSpan (Name "Bool")
    tList = TList noSpan

-- | What "Primordial.Syntax.Resolve" makes of a built-in value: a name of the prelude.
-- With the plain name, @Prelude.ord@ would mean a local variable @ord@. Without
-- name resolution, as in many tests, the plain names have to work as well.
builtinValue :: Name -> Name
builtinValue = Global preludeModule . unName

-- | Whether a built-in value is only there to define the prelude with.
onlyForPrelude :: Name -> Bool
onlyForPrelude = T.isPrefixOf "prim" . unName

infixr 0 -->

(-->) :: Type -> Type -> Type
(-->) = TFun noSpan

var :: Text -> Type
var = TVar noSpan . Name
