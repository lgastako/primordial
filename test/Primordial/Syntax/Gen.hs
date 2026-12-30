{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | QuickCheck generators for fixity-resolved syntax trees (no @*OpSeq@
-- nodes), all with 'noSpan', for round-trip testing against the parser.
module Primordial.Syntax.Gen
  ( genExpr
  , genModule
  , genModules
  , genPat
  , genType
  ) where

import Primordial.Prelude

import Test.QuickCheck ( Gen
                       , arbitrary
                       , choose
                       , elements
                       , frequency
                       , listOf
                       , oneof
                       , scale
                       , sized
                       , suchThat
                       , vectorOf
                       )

import qualified Data.Text as T

import Primordial.Syntax.AST

-- * Vocabulary

varIds, conIds, varOps, conOps :: [Text]
varIds = ["x", "y", "xs", "foo", "bar'", "z_1", "_a", "lettuce", "of'"]
conIds = ["Nil", "Cons", "Just", "T", "Pair2"]
varOps = ["+", "-", "*", "<>", "==", "++", "$", ".", "&&&", "<$>", "!"]
conOps = ["::", ":+", ":|"]

name :: [Text] -> Gen Name
name = map Name . elements

-- | A name where one is used: now and then with a module.
used :: [Text] -> Gen Name
used ns = frequency [ (4, name ns), (1, Qualified <$> elements ["S", "Shapes", "T"] <*> elements ns) ]

-- | Names usable in operator position: symbols, or identifiers in backticks.
anyOp :: ([Text] -> Gen Name) -> Gen Name
anyOp named = named (varOps <> conOps <> ["div", "elem", "Cons"])

-- | Split the size budget among children.
smaller :: Gen a -> Gen a
smaller = scale (`div` 3)

-- | 0 elements (unit) or 2-3 (a real tuple); never 1.
tupleOf :: Gen a -> Gen [a]
tupleOf g = do
  n <- elements [0, 2, 3]
  vectorOf n g

upTo :: Int -> Gen a -> Gen [a]
upTo n g = do
  k <- choose (0, n)
  vectorOf k g

-- * Literals

genLit :: Gen Literal
genLit = oneof
  [ LInt . abs <$> arbitrary
  , LChar <$> genChar
  , LString . T.pack <$> listOf genChar
  ]
  where
    -- Surrogates can't be represented in Text or written as \u{...}.
    genChar = arbitrary `suchThat` (\c -> c < '\xD800' || c > '\xDFFF')

-- * Types

genType :: Gen Type
genType = sized go
  where
    go n
      | n <= 1    = atom
      | otherwise = frequency
          [ (3, atom)
          , (2, TApp noSpan <$> sub <*> sub)
          , (2, TFun noSpan <$> sub <*> sub)
          , (1, TTuple noSpan <$> tupleOf sub)
          , (1, TList noSpan <$> sub)
          , (1, genRow)
          ]
      where
        sub = go (n `div` 3)
    genRow = do
      ls   <- upTo 3 (TCon noSpan <$> used conIds)
      rest <- if null ls then pure Nothing else elements [False, True] >>= \open ->
        if open then Just . TVar noSpan <$> name varIds else pure Nothing
      pure (TRow noSpan ls rest)
    atom = oneof
      [ TVar noSpan <$> name varIds
      , TCon noSpan <$> used conIds
      , pure (TCon noSpan (Name "[]"))
      ]

genContext :: Gen [Pred]
genContext = frequency [(1, pure []), (1, choose (1, 2) >>= \k -> vectorOf k constraint)]
  where
    constraint = Pred noSpan <$> used conIds <*> smaller genType

genSigType :: Gen Type
genSigType = genContext >>= \case
  []  -> genType
  ctx -> TQual noSpan ctx <$> genType

-- * Patterns

genPat :: Gen Pat
genPat = sized go
  where
    go n
      | n <= 1    = atom
      | otherwise = frequency
          [ (3, atom)
          , (2, PCon noSpan <$> used conIds <*> upTo 2 sub)
          , (2, (\o l r -> PCon noSpan o [l, r]) <$> used conOps <*> sub <*> sub)
          , (1, PRecord noSpan <$> used conIds <*> genFields sub)
          , (1, PAs noSpan <$> name varIds <*> sub)
          , (1, PTuple noSpan <$> tupleOf sub)
          , (1, PList noSpan <$> upTo 3 sub)
          ]
      where
        sub = go (n `div` 3)
    atom = oneof
      [ PVar noSpan <$> name varIds
      , pure (PWild noSpan)
      , PLit noSpan <$> genLit
      , (\c -> PCon noSpan c []) <$> used conIds
      ]

genFields :: Gen a -> Gen [Field a]
genFields g = choose (1, 2) >>= \k -> vectorOf k (Field noSpan <$> name varIds <*> g)

-- * Expressions

genExpr :: Gen Expr
genExpr = sized go
  where
    go n
      | n <= 1    = atom
      | otherwise = frequency
          [ (3, atom)
          , (3, EApp noSpan <$> sub <*> sub)
          , (3, EOp noSpan <$> anyOp used <*> sub <*> sub)
          , (1, ERecord noSpan <$> used conIds <*> genFields sub)
          , (2, (\e f -> EField noSpan e f []) <$> sub <*> name varIds)
          , (1, (\e fs -> EUpdate noSpan e fs []) <$> sub <*> genFields sub)
          , (1, ENeg noSpan <$> sub)
          , (1, ELam noSpan <$> pats1 <*> sub)
          , (1, ELet noSpan <$> smaller (genDecls localDecl) <*> sub)
          , (1, EIf noSpan <$> sub <*> sub <*> sub)
          , (1, ELamCase noSpan <$> upTo 3 (smaller genAlt))
          , (1, ECase noSpan <$> sub <*> upTo 3 (smaller genAlt))
          , (1, (\ss e -> EDo noSpan (ss <> [SExpr noSpan e])) <$> upTo 2 (genStmt sub) <*> sub)
          , (1, ETuple noSpan <$> tupleOf sub)
          , (1, EList noSpan <$> upTo 3 sub)
          , (1, EAnn noSpan <$> sub <*> smaller genSigType)
          ]
      where
        sub   = go (n `div` 3)
        pats1 = do
          k <- choose (1, 2)
          vectorOf k (smaller genPat)
    atom = oneof
      [ EVar noSpan <$> used (varIds <> varOps)
      , ECon noSpan <$> used (conIds <> conOps)
      , ELit noSpan <$> genLit
      ]

genStmt :: Gen Expr -> Gen Stmt
genStmt sub = oneof
  [ SExpr noSpan <$> sub
  , SBind noSpan <$> smaller genPat <*> sub
  , SLet noSpan <$> smaller (genDecls localDecl)
  ]

genAlt :: Gen CaseAlt
genAlt = CaseAlt noSpan <$> smaller genPat <*> genRhs

genRhs :: Gen Rhs
genRhs = sized $ \n -> do
  body <- frequency
    [ (3, Unguarded <$> smaller genExpr)
    , (1, Guarded <$> (choose (1, 2) >>= \k -> vectorOf k genGuard))
    ]
  ws <- if n > 4 then smaller (genDecls localDecl) else pure []
  pure (Rhs noSpan body ws)
  where
    genGuard = Guard noSpan <$> smaller genExpr <*> smaller genExpr

-- * Declarations

-- | Up to three declarations. Adjacent equations for the same name would be
-- merged into one function by the parser, so drop such repeats.
genDecls :: Gen Decl -> Gen [Decl]
genDecls g = dropRefixed [] . dedupe <$> upTo 3 g
  where
    -- An operator may only have one fixity declaration per block.
    dropRefixed seen = \case
      DFixity s f ops : rest ->
        case filter (`notElem` seen) (ordNub ops) of
          []   -> dropRefixed seen rest
          ops' -> DFixity s f ops' : dropRefixed (ops' <> seen) rest
      d : rest -> d : dropRefixed seen rest
      []       -> []
    dedupe = \case
      d1@(DFun _ n1 _) : DFun _ n2 _ : rest | n1 == n2 -> dedupe (d1 : rest)
      d : rest                                       -> d : dedupe rest
      []                                             -> []

localDecl :: Gen Decl
localDecl = frequency
  [ (3, genFun)
  , (1, DSig noSpan <$> (choose (1, 2) >>= \k -> vectorOf k (name (varIds <> varOps))) <*> smaller genSigType)
  , (1, genFixity)
  ]

topDecl :: Gen Decl
topDecl = frequency
  [ (4, localDecl)
  , (1, genData)
  , (1, DClass noSpan <$> genContext <*> name conIds <*> name varIds <*> genDecls member)
  , (1, DInstance noSpan mainModule <$> genContext <*> used conIds <*> smaller genType <*> genDecls member)
  , (1, DType noSpan <$> name conIds <*> upTo 2 genParam <*> smaller genType)
  ]

genFun :: Gen Decl
genFun = do
  n <- name (varIds <> varOps)
  k <- choose (1, 2)
  DFun noSpan n <$> vectorOf k genClause
  where
    genClause = Clause noSpan <$> upTo 2 (smaller genPat) <*> genRhs

genFixity :: Gen Decl
genFixity = do
  assoc <- elements [AssocLeft, AssocRight, AssocNone]
  prec  <- choose (0, 9)
  ops   <- choose (1, 2) >>= \k -> vectorOf k (anyOp name)
  pure (DFixity noSpan (OpFixity assoc prec) ops)

member :: Gen Decl
member = frequency [(2, genFun), (1, DSig noSpan <$> (pure <$> name varIds) <*> smaller genSigType)]

genParam :: Gen TypeParam
genParam = frequency [(3, pure AnyParam), (1, pure RowParam)] <*> name varIds

genData :: Gen Decl
genData = DData noSpan
  <$> name conIds
  <*> upTo 2 genParam
  <*> upTo 3 (oneof [prefixCon, recordCon, infixCon])
  <*> frequency [(2, pure []), (1, upTo 2 ((,) noSpan <$> used conIds))]
  where
    prefixCon = ConDecl noSpan <$> name conIds <*> pure [] <*> upTo 2 (smaller genType)
    recordCon = do
      fs <- choose (1, 3) >>= \k -> vectorOf k ((,) <$> name varIds <*> smaller genType)
      n  <- name conIds
      pure (ConDecl noSpan n (map fst fs) (map snd fs))
    infixCon  = ConDecl noSpan <$> name conOps <*> pure [] <*> vectorOf 2 (smaller genType)

genModule :: Gen Module
genModule = Module <$> oneof [pure Nothing, Just <$> genHeader] <*> upTo 2 genImport <*> genDecls topDecl

-- | Several modules, as one text can have them. The first is something that can be
-- seen in it, so not empty and without a header.
genModules :: Gen (NonEmpty Module)
genModules = (:|) <$> smaller genModule `suchThat` (/= Module Nothing [] []) <*> upTo 2 (smaller (Module . Just <$> genHeader <*> upTo 2 genImport <*> genDecls topDecl))

genHeader :: Gen Header
genHeader = Header noSpan <$> elements conIds <*> upTo 3 genEntity

genImport :: Gen Import
genImport = Import noSpan <$> elements conIds <*> oneof [pure Nothing, Just <$> elements conIds] <*> genList
  where
    genList = elements [Openly, Hiding] <*> upTo 3 genEntity

genEntity :: Gen Entity
genEntity = oneof
  [ (\n -> Entity noSpan n False) <$> name (varIds <> varOps <> conOps)
  , Entity noSpan <$> name conIds <*> arbitrary
  ]
