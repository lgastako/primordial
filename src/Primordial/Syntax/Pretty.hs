{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Render syntax back to source.
--
-- The output always re-parses to the same tree (that's a tested property),
-- which drives two choices: every binary operator application, negation and
-- type annotation is parenthesised, so fixities never matter; and every
-- layout block is placed with 'align' or 'nest' relative to its enclosing
-- item, so indentation is always valid.
module Primordial.Syntax.Pretty
  ( prettyDecl
  , prettyExpr
  , prettyModule
  , prettyPat
  , prettyType
  , render
  , renderModule
  , renderModules
  ) where

import Primordial.Prelude

import Prettyprinter                    ( Doc
                                        , LayoutOptions( LayoutOptions )
                                        , PageWidth( Unbounded )
                                        , align
                                        , braces
                                        , brackets
                                        , comma
                                        , concatWith
                                        , hardline
                                        , hsep
                                        , layoutPretty
                                        , nest
                                        , parens
                                        , pretty
                                        , punctuate
                                        , vsep
                                        , (<+>)
                                        )
import Prettyprinter.Render.Text        ( renderStrict )
import Numeric                          ( showHex )

import qualified Data.Char as C
import qualified Data.Text as T

import Primordial.Syntax.AST

render :: Doc ann -> Text
render = renderStrict . layoutPretty (LayoutOptions Unbounded)

renderModule :: Module -> Text
renderModule = render . prettyModule

-- | Several modules, all but the first with headers.
renderModules :: NonEmpty Module -> Text
renderModules = T.intercalate "\n" . map renderModule . toList

-- | Top-level declarations are separated by blank lines, except that a type
-- signature stays attached to the declaration after it.
prettyModule :: Module -> Doc ann
prettyModule (Module header is ds) = headerDoc <> importDocs <> go ds <> hardline
  where
    headerDoc = case header of
      Nothing               -> mempty
      Just (Header _ n es) ->
        "module" <+> pretty n <+> prettyEntities es <+> "where" <> hardline <> hardline
    importDocs = case is of
      [] -> mempty
      _  -> vsep (map prettyImport is) <> hardline <> hardline
    prettyImport (Import _ n alias items) =
      "import" <+> pretty n <> foldMap ((" as" <+>) . pretty) alias <> case items of
        Openly [] -> mempty
        Openly es -> " " <> prettyEntities es
        Hiding es -> " hiding" <+> prettyEntities es
    prettyEntities = parens . hsep . punctuate comma . map prettyEntity
    prettyEntity (Entity _ n withCons) = prettyVarName n <> (if withCons then "(..)" else mempty)
    go = \case
      []                          -> mempty
      [d]                         -> prettyDecl d
      d@DSig{} : rest@(DFun{} : _) -> prettyDecl d <> hardline <> go rest
      d : rest                    -> prettyDecl d <> hardline <> hardline <> go rest

-- * Declarations

prettyDecl :: Decl -> Doc ann
prettyDecl = \case
  DSig _ ns t ->
    hsep (punctuate comma (map prettyVarName ns)) <+> ":" <+> prettyType t
  DFun _ n clauses ->
    vsep (map (prettyClause n) clauses)
  DData _ n vs cons ds ->
    hsep ("data" : prettyName n : map prettyParam vs)
      <> (if null cons then mempty
          else " =" <+> concatWith (\a b -> a <+> "|" <+> b) (map prettyCon cons))
      <> (if null ds then mempty
          else " deriving" <+> parens (hsep (punctuate comma (map (prettyName . snd) ds))))
  DClass _ ctx n v ds ->
    "class " <> prettyContext ctx <> prettyName n <+> prettyName v <> prettyMembers ds
  DInstance _ _ ctx n t ds ->
    "instance " <> prettyContext ctx <> prettyName n <+> prettyTypeAt 2 t <> prettyMembers ds
  DType _ n vs t ->
    hsep ("type" : prettyName n : map prettyParam vs) <+> "=" <+> prettyType t
  DFixity _ (OpFixity assoc prec) ns ->
    assocKeyword assoc <+> pretty prec <+> hsep (punctuate comma (map prettyOpName ns))
  where
    prettyMembers = \case
      [] -> mempty
      ds -> " where" <> nest 2 (hardline <> vsep (map prettyDecl ds))
    prettyParam = \case
      AnyParam v -> prettyName v
      RowParam v -> braces (prettyName v)
    prettyCon (ConDecl _ n _ [l, r])
      | isOperatorName n = prettyTypeAt 1 l <+> prettyName n <+> prettyTypeAt 1 r
    prettyCon (ConDecl _ n fs@(_ : _) ts) = prettyName n <+> prettyFields
      [ prettyName f <+> ":" <+> prettyType t | (f, t) <- zip fs ts ]
    prettyCon (ConDecl _ n [] ts) = hsep (prettyName n : map (prettyTypeAt 2) ts)
    assocKeyword = \case
      AssocLeft  -> "infixl"
      AssocRight -> "infixr"
      AssocNone  -> "infix"

-- | Operators with two arguments are defined infix: @x +++ y = ...@.
prettyClause :: Name -> Clause -> Doc ann
prettyClause n (Clause _ ps r) = lhs <> prettyRhs "=" r
  where
    lhs = case ps of
      [l, r'] | isOperatorName n ->
        prettyPatAt 1 l <+> prettyName n <+> prettyPatAt 1 r'
      _ -> hsep (prettyVarName n : map (prettyPatAt 2) ps)

-- | Starts with a space (unguarded) or a newline (guarded).
prettyRhs :: Doc ann -> Rhs -> Doc ann
prettyRhs sep (Rhs _ body ws) = bodyDoc <> whereDoc
  where
    bodyDoc = case body of
      Unguarded e -> " " <> sep <+> prettyExpr e
      Guarded gs  -> nest 2 (mconcat (map guardDoc gs))
    guardDoc (Guard _ cond e) =
      hardline <> "|" <+> prettyExpr cond <+> sep <+> prettyExpr e
    whereDoc = case ws of
      [] -> mempty
      _  -> nest 2 (hardline <> "where" <> nest 2 (hardline <> vsep (map prettyDecl ws)))

-- * Expressions

prettyExpr :: Expr -> Doc ann
prettyExpr = prettyExprAt 0

-- | Levels: 0 anything; 1 an operand or function (application allowed);
-- 2 an argument (atomic only).
prettyExprAt :: Int -> Expr -> Doc ann
prettyExprAt lvl = \case
  EVar _ n     -> prettyVarName n
  ECon _ n     -> prettyVarName n
  ELit _ l     -> prettyLit l
  EApp _ f x   -> wrapIf (lvl > 1) (prettyExprAt 1 f <+> prettyExprAt 2 x)
  ERecord _ n fs -> prettyName n <+> prettyFields (map (fieldDoc prettyExpr) fs)
  EField _ e n _ -> operand e <> "." <> prettyName n
  EUpdate _ e fs _ -> operand e <+> prettyFields (map (fieldDoc prettyExpr) fs)
  ELam _ ps b  -> wrapIf (lvl > 0) $
    "\\" <> hsep (map (prettyPatAt 2) ps) <+> "->" <+> prettyExpr b
  ELamCase _ as -> wrapIf (lvl > 0) . align $ "\\case" <> alternatives as
  ELet _ ds b  -> wrapIf (lvl > 0) . align $ vsep
    [ "let" <+> align (vsep (map prettyDecl ds))
    , "in" <+> prettyExpr b
    ]
  EIf _ c t e  -> wrapIf (lvl > 0) $
    "if" <+> prettyExpr c <+> "then" <+> prettyExpr t <+> "else" <+> prettyExpr e
  ECase _ e as -> wrapIf (lvl > 0) . align $
    "case" <+> prettyExpr e <+> "of" <> alternatives as
  EDo _ ss     -> wrapIf (lvl > 0) . align $
    "do" <> nest 2 (mconcat (map ((hardline <>) . prettyStmt) ss))
  ETuple _ es  -> parens (hsep (punctuate comma (map prettyExpr es)))
  EList _ es   -> brackets (hsep (punctuate comma (map prettyExpr es)))
  EAnn _ e t   -> parens (prettyExprAt 1 e <+> ":" <+> prettyType t)
  ENeg _ e     -> parens ("-" <+> prettyExprAt 1 e)
  EOp _ n l r  -> parens (prettyExprAt 1 l <+> prettyOpName n <+> prettyExprAt 1 r)
  EOpSeq _ is  -> parens (hsep (map opItem is))
  where
    -- Just.f would be a name in a module, and Just { ... } a new record.
    operand = \case
      ECon _ n | not (isOperatorName n) -> parens (prettyName n)
      e                                 -> prettyExprAt 2 e
    prettyStmt = \case
      SBind _ p e -> prettyPat p <+> "<-" <+> prettyExpr e
      SLet _ ds   -> "let" <+> align (vsep (map prettyDecl ds))
      -- Its 'in' would be a statement of its own.
      SExpr _ e@ELet{} -> prettyExprAt 1 e
      SExpr _ e   -> prettyExpr e
    alternatives as = nest 2 (mconcat (map ((hardline <>) . prettyAlt) as))
    prettyAlt (CaseAlt _ p r) = prettyPat p <> prettyRhs "->" r
    opItem = \case
      OpOperand e    -> prettyExprAt 1 e
      OpOperator _ n -> prettyOpName n
      OpNegate _     -> "-"

-- * Patterns

prettyPat :: Pat -> Doc ann
prettyPat = prettyPatAt 0

-- | Levels: 0 anything; 1 a constructor application; 2 atomic only.
prettyPatAt :: Int -> Pat -> Doc ann
prettyPatAt lvl = \case
  PVar _ n      -> prettyName n
  PWild _       -> "_"
  PAs _ n p     -> prettyName n <> "@" <> prettyPatAt 2 p
  PLit _ l      -> prettyLit l
  PCon _ n []   -> prettyVarName n
  PCon _ n [l, r]
    | isOperatorName n ->
        parens (prettyPatAt 1 l <+> prettyName n <+> prettyPatAt 1 r)
  PCon _ n ps   -> wrapIf (lvl > 1) (hsep (prettyName n : map (prettyPatAt 2) ps))
  PRecord _ n fs -> prettyName n <+> prettyFields (map (fieldDoc prettyPat) fs)
  PTuple _ ps   -> parens (hsep (punctuate comma (map prettyPat ps)))
  PList _ ps    -> brackets (hsep (punctuate comma (map prettyPat ps)))
  POpSeq _ is   -> parens (hsep (map opItem is))
  where
    opItem = \case
      OpOperand p    -> prettyPatAt 1 p
      OpOperator _ n -> prettyOpName n
      OpNegate _     -> "-"

-- * Records

prettyFields :: [Doc ann] -> Doc ann
prettyFields fs = "{" <+> hsep (punctuate comma fs) <+> "}"

fieldDoc :: (a -> Doc ann) -> Field a -> Doc ann
fieldDoc f (Field _ n x) = prettyName n <+> "=" <+> f x

-- * Types

prettyType :: Type -> Doc ann
prettyType = prettyTypeAt 0

-- | Levels: 0 anything; 1 an application; 2 atomic only.
prettyTypeAt :: Int -> Type -> Doc ann
prettyTypeAt lvl = \case
  TVar _ n    -> prettyName n
  TCon _ n    -> prettyName n
  TApp _ f x  -> wrapIf (lvl > 1) (prettyTypeAt 1 f <+> prettyTypeAt 2 x)
  TFun _ a b  -> wrapIf (lvl > 0) (prettyTypeAt 1 a <+> "->" <+> prettyTypeAt 0 b)
  TTuple _ ts -> parens (hsep (punctuate comma (map prettyType ts)))
  TList _ t   -> brackets (prettyType t)
  TQual _ ctx t -> wrapIf (lvl > 0) (prettyContext ctx <> prettyType t)
  TRow _ ls r -> braces $ hsep (punctuate comma (map prettyType ls))
    <> maybe mempty (\t -> " |" <+> prettyType t) r

-- | With a space after it, if there is one.
prettyContext :: [Pred] -> Doc ann
prettyContext = \case
  []  -> mempty
  [c] -> single c <> " => "
  cs' -> parens (hsep (punctuate comma (map single cs'))) <> " => "
  where
    single (Pred _ n t) = prettyName n <+> prettyTypeAt 2 t

-- * Names and literals

prettyName :: Name -> Doc ann
prettyName = pretty . writtenName

-- | A name in a value position: operators get parentheses, @(+)@.
prettyVarName :: Name -> Doc ann
prettyVarName n
  | isOperatorName n = parens (prettyName n)
  | otherwise        = prettyName n

-- | A name in an operator position: identifiers get backticks, @`div`@.
prettyOpName :: Name -> Doc ann
prettyOpName n
  | isOperatorName n = prettyName n
  | otherwise        = "`" <> prettyName n <> "`"

prettyLit :: Literal -> Doc ann
prettyLit = \case
  LInt i    -> pretty i
  LChar c   -> pretty ("'" <> escapeChar '\'' c <> "'")
  LString t -> pretty ("\"" <> T.concatMap (escapeChar '"') t <> "\"")

-- | Escape one character for a literal delimited by @quote@, using exactly
-- the escapes the lexer accepts.
escapeChar :: Char -> Char -> Text
escapeChar quote c
  | c == quote                     = T.pack ['\\', c]
  | c == '\\'                      = "\\\\"
  | c == '\n'                      = "\\n"
  | c == '\t'                      = "\\t"
  | c == '\r'                      = "\\r"
  | C.isPrint c && c /= '\0'       = T.singleton c
  | otherwise                      = "\\u{" <> T.pack (showHex (C.ord c) "") <> "}"

wrapIf :: Bool -> Doc ann -> Doc ann
wrapIf True  = parens
wrapIf False = identity
