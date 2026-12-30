{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications  #-}

-- | The surface syntax tree, as produced by the parser.
--
-- Every node carries a 'Span'. Operator sequences are parsed flat into
-- 'EOpSeq' / 'POpSeq' and turned into 'EOp' / 'ENeg' / 'PCon' by
-- "Primordial.Syntax.Fixity"; nothing after fixity resolution should ever see
-- an @*OpSeq@ node.
module Primordial.Syntax.AST
  ( -- * Source locations
    Pos(..)
  , Span(..)
  , Stmt(..)
  , noSpan
  , joinSpan
  , stripSpans
    -- * Names
  , Name(..)
  , isConName
  , isOperatorName
  , compilerModules
  , handlersModule
  , mainModule
  , preludeModule
  , unName
  , writtenName
    -- * Syntax
  , Assoc(..)
  , Body(..)
  , CaseAlt(..)
  , Clause(..)
  , ConDecl(..)
  , Pred(..)
  , Decl(..)
  , Entity(..)
  , Expr(..)
  , Field(..)
  , Guard(..)
  , Header(..)
  , Import(..)
  , ImportList(..)
  , Literal(..)
  , Module(..)
  , OpFixity(..)
  , OpItem(..)
  , Pat(..)
  , Rhs(..)
  , Type(..)
  , TypeParam(..)
  , nameOfModule
  , paramName
    -- * Spans of nodes
  , declSpan
  , exprSpan
  , patSpan
  , typeSpan
  , typeVars
    -- * Traversals
  , declParts
  , desugarDo
  , exprParts
  , isBindLambda
  ) where

import Primordial.Prelude

import Control.Lens                ( over )
import Data.Generics.Product.Types ( HasTypes
                                   , types
                                   )

import qualified Data.Char as C
import qualified Data.Text as T

-- * Source locations

-- | A 1-based line and column.
data Pos = Pos
  { posLine   :: !Int
  , posColumn :: !Int
  } deriving (Eq, Generic, Ord, Show)

-- | The region of source a node came from: 'spanEnd' is the position just
-- after the node's last character.
data Span = Span
  { spanStart :: !Pos
  , spanEnd   :: !Pos
  } deriving (Eq, Generic, Ord, Show)

-- | The span of nodes that did not come from source (generated or desugared).
noSpan :: Span
noSpan = Span (Pos 0 0) (Pos 0 0)

-- | The smallest span covering both arguments, assuming the first comes first.
joinSpan :: Span -> Span -> Span
joinSpan a b = Span (spanStart a) (spanEnd b)

-- | Replace every span inside a value with 'noSpan', for comparing trees
-- structurally.
stripSpans :: HasTypes s Span => s -> s
stripSpans = over (types @Span) (const noSpan)

-- * Names

-- | The parser makes plain and qualified names. "Primordial.Syntax.Resolve" turns
-- those that stand for a top-level definition into global ones; what is left as it
-- was is local or built in.
data Name
  = Name Text
  | Qualified Text Text -- ^ @Shapes.area@: what an import calls the module, and the name in it
  | Global Text Text    -- ^ the module that defines it, and its name there
  deriving (Eq, Generic, Ord, Show)

-- | A name without its module.
unName :: Name -> Text
unName = \case
  Name t        -> t
  Qualified _ t -> t
  Global _ t    -> t

-- | A name as it was written.
writtenName :: Name -> Text
writtenName = \case
  Qualified q t -> q <> "." <> t
  n             -> unName n

-- | The module of a program that doesn't say otherwise, the prelude, and the
-- module for handling operations.
mainModule, preludeModule, handlersModule :: Text
mainModule     = "Main"
preludeModule  = "Prelude"
handlersModule = "Handlers"

-- | The modules that come with the compiler. A program can't have one of these names.
compilerModules :: [Text]
compilerModules = [ preludeModule, "Bytes", handlersModule, "List", "Map", "Set" ]

-- | Constructors start with an upper-case letter; constructor operators start
-- with @:@ (like the list constructor @::@).
isConName :: Name -> Bool
isConName n = case T.uncons (unName n) of
  Just (c, _) -> C.isUpper c || c == ':'
  Nothing     -> False

-- | Operators are made of symbol characters (@+@, @<>@, @:@); identifiers are
-- not, even when used infix with backticks.
isOperatorName :: Name -> Bool
isOperatorName n = case T.uncons (unName n) of
  Just (c, _) -> not (C.isAlpha c || c == '_')
  Nothing     -> False

-- * Syntax

data Literal
  = LInt Integer
  | LChar Char
  | LString Text
  deriving (Eq, Generic, Show)

data Type
  = TVar Span Name
  | TCon Span Name
  | TApp Span Type Type
  | TFun Span Type Type
  | TTuple Span [Type]       -- ^ @()@ is the empty tuple; never one element
  | TList Span Type
  | TRow Span [Type] (Maybe Type)
    -- ^ @{A, B | r}@: a row of effects. The labels are type constructors and the
    -- rest, if there is one, is a type variable. Without labels, never a rest.
  | TQual Span [Pred] Type
    -- ^ @Eq a => a -> Bool@: only as the whole type of a signature or annotation, and never
    -- without constraints
  deriving (Eq, Generic, Show)

-- | A statement of a @do@ block.
data Stmt
  = SBind Span Pat Expr -- ^ @p <- e@
  | SLet Span [Decl]    -- ^ @let ds@, for the statements after it
  | SExpr Span Expr
  deriving (Eq, Generic, Show)

-- | @Eq a@: that a type has an instance of a class.
data Pred = Pred Span Name Type
  deriving (Eq, Generic, Show)

-- | One element of a flat, not yet fixity-resolved operator sequence.
data OpItem a
  = OpOperand a
  | OpOperator Span Name
  | OpNegate Span            -- ^ prefix @-@ (expressions only)
  deriving (Eq, Foldable, Functor, Generic, Show, Traversable)

data Pat
  = PVar Span Name
  | PWild Span
  | PAs Span Name Pat        -- ^ @x\@p@: the whole value, if it matches
  | PLit Span Literal
  | PCon Span Name [Pat]     -- ^ also resolved constructor operators: @x :: xs@
  | PRecord Span Name [Field Pat]
    -- ^ @Message { text = t }@; name resolution makes a 'PCon' of it
  | PTuple Span [Pat]        -- ^ @()@ is the empty tuple; never one element
  | PList Span [Pat]
  | POpSeq Span [OpItem Pat] -- ^ unresolved; removed by fixity resolution
  deriving (Eq, Generic, Show)

data Expr
  = EVar Span Name
  | ECon Span Name
  | ELit Span Literal
  | EApp Span Expr Expr
  | ERecord Span Name [Field Expr]
    -- ^ @Message { text = "hi" }@; name resolution makes applications of it
  | EField Span Expr Name [Name]
    -- ^ @m.text@. The type of @m@ decides which record that is: name resolution adds the
    -- constructors in scope that have the field, and the type checker makes a 'ECase' of it.
  | EUpdate Span Expr [Field Expr] [Name]
    -- ^ @m { text = "hi" }@, likewise with the constructors that have all the fields
  | ELam Span [Pat] Expr
  | ELamCase Span [CaseAlt]
    -- ^ @\\case { ... }@; name resolution makes a function with a 'ECase' of it
  | ELet Span [Decl] Expr
  | EIf Span Expr Expr Expr
  | ECase Span Expr [CaseAlt]
  | EDo Span [Stmt]
    -- ^ The last statement is an expression. The type checker makes applications of '>>=' of it
    -- ('desugarDo').
  | ETuple Span [Expr]        -- ^ @()@ is the empty tuple; never one element
  | EList Span [Expr]
  | EAnn Span Expr Type       -- ^ @e : t@
  | ENeg Span Expr            -- ^ prefix negation, after fixity resolution
  | EOp Span Name Expr Expr   -- ^ binary operator, after fixity resolution
  | EOpSeq Span [OpItem Expr] -- ^ unresolved; removed by fixity resolution
  deriving (Eq, Generic, Show)

-- | @text = x@ in an expression or a pattern. Fields have a namespace of their own, so
-- these names are never resolved.
data Field a = Field Span Name a
  deriving (Eq, Foldable, Functor, Generic, Show, Traversable)

-- | The right-hand side of an equation or case alternative, with its @where@
-- bindings (which scope over all guards).
data Rhs = Rhs Span Body [Decl]
  deriving (Eq, Generic, Show)

data Body
  = Unguarded Expr
  | Guarded [Guard]
  deriving (Eq, Generic, Show)

-- | @| condition = result@ (or @->@ in a case alternative).
data Guard = Guard Span Expr Expr
  deriving (Eq, Generic, Show)

-- | One equation of a function: its argument patterns and right-hand side.
data Clause = Clause Span [Pat] Rhs
  deriving (Eq, Generic, Show)

data CaseAlt = CaseAlt Span Pat Rhs
  deriving (Eq, Generic, Show)

data Assoc
  = AssocLeft
  | AssocRight
  | AssocNone
  deriving (Eq, Generic, Ord, Show)

data OpFixity = OpFixity Assoc Int
  deriving (Eq, Generic, Show)

-- | A parameter of a data type or synonym.
data TypeParam
  = AnyParam Name   -- ^ @a@: a type or a row of effects, depending on how it is used
  | RowParam Name   -- ^ @{r}@: a row of effects
  deriving (Eq, Generic, Show)

paramName :: TypeParam -> Name
paramName = \case
  AnyParam n -> n
  RowParam n -> n

-- | A constructor with the types of its arguments. In a record, each has a name; otherwise
-- there are no names.
data ConDecl = ConDecl Span Name [Name] [Type]
  deriving (Eq, Generic, Show)

data Decl
  = DSig Span [Name] Type                 -- ^ @f, g : t@
  | DFun Span Name [Clause]               -- ^ all adjacent equations for one name
  | DData Span Name [TypeParam] [ConDecl] [(Span, Name)]
    -- ^ @data T a = C a | D deriving (Eq, Show)@
  | DClass Span [Pred] Name Name [Decl]
    -- ^ @class Eq a => Ord a where ...@: its superclasses, name, variable, and the
    -- signatures and defaults of its methods
  | DInstance Span Text [Pred] Name Type [Decl]
    -- ^ @instance Eq a => Eq [a] where ...@: the module it is in (which name resolution
    -- fills in), its context, class, type and methods
  | DType Span Name [TypeParam] Type      -- ^ @type T a = t@
  | DFixity Span OpFixity [Name]          -- ^ @infixl 6 +, -@
  deriving (Eq, Generic, Show)

data Module = Module
  { moduleHeader  :: Maybe Header
  , moduleImports :: [Import]
  , moduleDecls   :: [Decl]
  } deriving (Eq, Generic, Show)

-- | @module Shapes (Shape, area) where@: the name of a module and what it exports.
data Header = Header Span Text [Entity]
  deriving (Eq, Generic, Show)

-- | @import Shapes as S (area)@: the module, what it is called here if that
-- is something else, and the list.
data Import = Import Span Text (Maybe Text) ImportList
  deriving (Eq, Generic, Show)

data ImportList
  = Openly [Entity]  -- ^ what can also be written without the module, if anything
  | Hiding [Entity]
  deriving (Eq, Generic, Show)

-- | A name in the list of an import or a header, and whether it comes with a type's
-- constructors: @T(..)@.
data Entity = Entity Span Name Bool
  deriving (Eq, Generic, Show)

-- | A module without a header is the program itself.
nameOfModule :: Module -> Text
nameOfModule m = case moduleHeader m of
  Just (Header _ n _) -> n
  Nothing             -> mainModule

-- * Spans of nodes

exprSpan :: Expr -> Span
exprSpan = \case
  EVar s _     -> s
  ECon s _     -> s
  ELit s _     -> s
  EApp s _ _   -> s
  ERecord s _ _ -> s
  EField s _ _ _ -> s
  EUpdate s _ _ _ -> s
  ELam s _ _   -> s
  ELamCase s _ -> s
  ELet s _ _   -> s
  EIf s _ _ _  -> s
  ECase s _ _  -> s
  EDo s _      -> s
  ETuple s _   -> s
  EList s _    -> s
  EAnn s _ _   -> s
  ENeg s _     -> s
  EOp s _ _ _  -> s
  EOpSeq s _   -> s

patSpan :: Pat -> Span
patSpan = \case
  PVar s _   -> s
  PWild s    -> s
  PAs s _ _  -> s
  PLit s _   -> s
  PCon s _ _ -> s
  PRecord s _ _ -> s
  PTuple s _ -> s
  PList s _  -> s
  POpSeq s _ -> s

typeSpan :: Type -> Span
typeSpan = \case
  TVar s _   -> s
  TCon s _   -> s
  TApp s _ _ -> s
  TFun s _ _ -> s
  TTuple s _ -> s
  TList s _  -> s
  TRow s _ _ -> s
  TQual s _ _ -> s

declSpan :: Decl -> Span
declSpan = \case
  DSig s _ _      -> s
  DFun s _ _      -> s
  DData s _ _ _ _ -> s
  DClass s _ _ _ _ -> s
  DInstance s _ _ _ _ _ -> s
  DType s _ _ _   -> s
  DFixity s _ _   -> s

-- * Traversals

-- | The variables of a type.
typeVars :: Type -> [Name]
typeVars = \case
  TVar _ n    -> [n]
  TCon _ _    -> []
  TApp _ f x  -> typeVars f <> typeVars x
  TFun _ a b  -> typeVars a <> typeVars b
  TTuple _ ts -> concatMap typeVars ts
  TList _ t   -> typeVars t
  TRow _ _ r  -> foldMap typeVars r
  TQual _ _ t -> typeVars t

-- | The declarations and expressions directly inside an expression, also those in the
-- alternatives of a @case@.
exprParts :: Applicative f => (Decl -> f Decl) -> (Expr -> f Expr) -> Expr -> f Expr
exprParts d f = \case
  e@EVar{}         -> pure e
  e@ECon{}         -> pure e
  e@ELit{}         -> pure e
  EApp s g x       -> EApp s <$> f g <*> f x
  ERecord s c fs   -> ERecord s c <$> traverse (traverse f) fs
  EField s e n cons -> (\e' -> EField s e' n cons) <$> f e
  EUpdate s e fs cons -> (\e' fs' -> EUpdate s e' fs' cons) <$> f e <*> traverse (traverse f) fs
  ELam s ps b      -> ELam s ps <$> f b
  ELet s ds b      -> ELet s <$> traverse d ds <*> f b
  EIf s c t e      -> EIf s <$> f c <*> f t <*> f e
  ELamCase s as    -> ELamCase s <$> traverse alt as
  ECase s e as     -> ECase s <$> f e <*> traverse alt as
  EDo s ss         -> EDo s <$> traverse (stmtParts d f) ss
  ETuple s es      -> ETuple s <$> traverse f es
  EList s es       -> EList s <$> traverse f es
  EAnn s e t       -> (\e' -> EAnn s e' t) <$> f e
  ENeg s e         -> ENeg s <$> f e
  EOp s n l r      -> EOp s n <$> f l <*> f r
  EOpSeq s is      -> EOpSeq s <$> traverse (traverse f) is
  where
    alt (CaseAlt s p r) = CaseAlt s p <$> rhsParts d f r

stmtParts :: Applicative f => (Decl -> f Decl) -> (Expr -> f Expr) -> Stmt -> f Stmt
stmtParts d f = \case
  SBind s p e -> SBind s p <$> f e
  SLet s ds   -> SLet s <$> traverse d ds
  SExpr s e   -> SExpr s <$> f e

-- | @do@ without the sugar, given what sequences two parts: @e; rest@ is @e >>= \_ -> rest@,
-- @p <- e; rest@ is @e >>= \p -> rest@ and @let ds; rest@ is @let ds in rest@. The function
-- for a @<-@ has the span of its pattern, which 'isBindLambda' recognises.
desugarDo :: (Span -> Expr -> Expr -> Expr) -> [Stmt] -> Expr
desugarDo bind = \case
  [SExpr _ e]        -> e
  SExpr s e : rest   -> bind s e (ELam s [PWild s] (desugarDo bind rest))
  SBind s p e : rest -> bind s e (ELam (patSpan p) [p] (desugarDo bind rest))
  SLet s ds : rest   -> ELet s ds (desugarDo bind rest)
  []                 -> panic "Primordial.Syntax.AST: a do block without a result"

-- | Whether a function with this span and these patterns was made of a @<-@ in a @do@
-- block. One that was written as such begins with its backslash, before the pattern.
isBindLambda :: Span -> [Pat] -> Bool
isBindLambda s = \case
  [p] -> patSpan p == s
  _   -> False

-- | The outermost declarations and expressions inside a declaration.
declParts :: Applicative f => (Decl -> f Decl) -> (Expr -> f Expr) -> Decl -> f Decl
declParts d f = \case
  DFun s n clauses -> DFun s n <$> traverse (\(Clause s' ps r) -> Clause s' ps <$> rhsParts d f r) clauses
  DClass s ctx c v ds -> DClass s ctx c v <$> traverse d ds
  DInstance s m ctx c t ds -> DInstance s m ctx c t <$> traverse d ds
  other            -> pure other

rhsParts :: Applicative f => (Decl -> f Decl) -> (Expr -> f Expr) -> Rhs -> f Rhs
rhsParts d f (Rhs s body ws) = Rhs s <$> body' <*> traverse d ws
  where
    body' = case body of
      Unguarded e -> Unguarded <$> f e
      Guarded gs  -> Guarded <$> traverse (\(Guard s' c e) -> Guard s' <$> f c <*> f e) gs
