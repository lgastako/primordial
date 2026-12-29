{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The surface-syntax parser. Produces unresolved operator sequences
-- ('EOpSeq', 'POpSeq'); see "Primordial.Syntax.Fixity".
--
-- Grammar sketch (layout blocks marked @{ }@; @::=@ here is grammar notation,
-- not the cons operator):
--
-- > module  ::= { import } { topdecl }
-- > import  ::= 'import' Con ['hiding' '(' item (',' item)* ')']
-- > item    ::= var | '(' op ')' | Con ['(' '..' ')']
-- > topdecl ::= 'data' Con var* ['=' condecl ('|' condecl)*]
-- >           | 'type' Con var* '=' type
-- >           | decl
-- > condecl ::= btype conop btype | Con atype*
-- > decl    ::= fixity | var (',' var)* ':' type | lhs rhs('=')
-- > atype   ::= var | Con | '(' [type (',' type)*] ')' | '[' type ']'
-- >           | '{' [Con (',' Con)* ['|' var]] '}'
-- > lhs     ::= var apat* | pat10 varop pat10
-- > rhs(s)  ::= (s exp | ('|' exp s exp)+) ['where' { decl }]
-- > exp     ::= opseq [':' type]
-- > opseq   ::= ['-'] lexp (op ['-'] lexp)*
-- > lexp    ::= '\' apat+ '->' exp | 'let' { decl } 'in' exp
-- >           | 'if' exp 'then' exp 'else' exp | 'case' exp 'of' { alt }
-- >           | 'do' { stmt }
-- >           | aexp+
-- > alt     ::= pat rhs('->')
-- > stmt    ::= pat '<-' exp | 'let' { decl } | exp
--
-- A @do@ block is desugared as it is parsed, into applications of the
-- prelude's @bindEff@ (see "Primordial.Syntax.Parser.desugarDo"); there is no
-- @do@ node in the tree. Statements are sequenced with @bindEff@ and a lambda,
-- so a refutable pattern in a bind is a non-exhaustive lambda, which the
-- exhaustiveness check rejects.
--
-- In the condition of a case alternative's guard, the type in an unparenthesised
-- annotation is a @btype@: a @->@ there ends the guard.
module Primordial.Syntax.Parser
  ( parseExpr
  , parseModule
  , parsePat
  , parseType
  ) where

import Primordial.Prelude hiding ( try )

import Control.Monad.Fail ( fail )
import Text.Megaparsec    ( eof
                          , option
                          , sepBy
                          , sepBy1
                          , try
                          , (<?>)
                          )

import qualified Text.Megaparsec as MP

import Primordial.Syntax.AST
import Primordial.Syntax.Lexer

-- * Entry points

parseModule :: FilePath -> Text -> Either ParseError Module
parseModule = runParser (moduleP <* eof)

parseExpr :: FilePath -> Text -> Either ParseError Expr
parseExpr = runParser (expr <* eof)

parsePat :: FilePath -> Text -> Either ParseError Pat
parsePat = runParser (pat <* eof)

parseType :: FilePath -> Text -> Either ParseError Type
parseType = runParser (typeP <* eof)

-- * Declarations

moduleP :: Parser Module
moduleP = Module <$> block importDecl <*> (groupClauses <$> block topDecl)

importDecl :: Parser Import
importDecl = withSpan $ do
  keyword "import"
  n     <- Name <$> conId
  items <- option [] (keyword "hiding" *> punct '(' *> sepBy item (punct ',') <* punct ')')
  pure (\s -> Import s n items)
  where
    item = withSpan (valueItem <|> conItem)
    valueItem = do
      n <- varName <|> Name <$> (punct '(' *> conSym <* punct ')')
      pure (\s -> ImportItem s n False)
    conItem = do
      n        <- Name <$> conId
      withCons <- option False (True <$ (punct '(' *> reservedOp ".." <* punct ')'))
      pure (\s -> ImportItem s n withCons)

topDecl :: Parser Decl
topDecl = dataDecl <|> typeDecl <|> localDecl

-- | Declarations allowed in @let@ and @where@ blocks.
localDecl :: Parser Decl
localDecl = fixityDecl <|> sigDecl <|> funClause

-- | Merge adjacent equations for the same name into one 'DFun'.
groupClauses :: [Decl] -> [Decl]
groupClauses = foldr step []
  where
    step (DFun s n cs1) (DFun s' n' cs2 : rest)
      | n == n' = DFun (joinSpan s s') n (cs1 <> cs2) : rest
    step d rest = d : rest

dataDecl :: Parser Decl
dataDecl = withSpan $ do
  keyword "data"
  n    <- Name <$> conId
  vs   <- many (Name <$> varId)
  cons <- option [] (reservedOp "=" *> sepBy1 conDecl (reservedOp "|"))
  pure (\s -> DData s n vs cons)
  where
    conDecl = withSpan (try infixCon <|> prefixCon)
    infixCon = do
      l <- btype
      n <- Name <$> (conSym <|> backtick conId)
      r <- btype
      pure (\s -> ConDecl s n [l, r])
    prefixCon = do
      n  <- Name <$> conId
      ts <- many atype
      pure (\s -> ConDecl s n ts)

typeDecl :: Parser Decl
typeDecl = withSpan $ do
  keyword "type"
  n  <- Name <$> conId
  vs <- many (Name <$> varId)
  reservedOp "="
  t <- typeP
  pure (\s -> DType s n vs t)

fixityDecl :: Parser Decl
fixityDecl = withSpan $ do
  assoc <- MP.choice
    [ AssocLeft  <$ keyword "infixl"
    , AssocRight <$ keyword "infixr"
    , AssocNone  <$ keyword "infix"
    ]
  prec <- integer
  when (prec > 9) $ fail "operator precedence must be between 0 and 9"
  -- A comma only continues the list if an operator follows it, so a block
  -- ending in a fixity declaration can be followed by a comma on the same
  -- line, as in @(case e of p -> x where infix 4 ==, y)@.
  ops <- (:) <$> opName <*> many (try (punct ',' *> opName))
  pure (\s -> DFixity s (OpFixity assoc (fromIntegral prec)) ops)
  where
    opName = Name <$> (varSym <|> conSym <|> backtick (varId <|> conId))

sigDecl :: Parser Decl
sigDecl = withSpan $ do
  ns <- try (sepBy1 varName (punct ',') <* reservedOp ":")
  t  <- typeP
  pure (\s -> DSig s ns t)

-- | One equation; 'groupClauses' merges equations into functions.
funClause :: Parser Decl
funClause = withSpan $ do
  (n, ps) <- try infixLhs <|> prefixLhs
  r       <- rhs typeP (reservedOp "=")
  pure (\s -> DFun s n [Clause s ps r])
  where
    infixLhs = do
      l  <- conAppPat
      op <- Name <$> (varSym <|> backtick varId)
      r  <- conAppPat
      pure (op, [l, r])
    prefixLhs = (,) <$> varName <*> many apat

-- | A variable name, or a variable operator in parentheses: @f@, @(+)@.
varName :: Parser Name
varName = Name <$> (varId <|> try (punct '(' *> varSym <* punct ')'))
  <?> "variable"

-- | A right-hand side whose separator is @=@ (equations) or @->@ (case
-- alternatives).
rhs :: Parser Type -> Parser () -> Parser Rhs
rhs guardAnn sep = withSpan $ do
  body <- guardedBody <|> unguardedBody
  ws   <- option [] (keyword "where" *> (groupClauses <$> block localDecl))
  pure (\s -> Rhs s body ws)
  where
    unguardedBody = Unguarded <$> (sep *> expr)
    guardedBody   = Guarded <$> some guardP
    guardP    = withSpan $ do
      reservedOp "|"
      cond <- exprWith guardAnn
      sep
      e <- expr
      pure (\s -> Guard s cond e)

-- * Types

typeP :: Parser Type
typeP = do
  t <- btype
  option t $ do
    reservedOp "->"
    r <- typeP
    pure (TFun (joinSpan (typeSpan t) (typeSpan r)) t r)

btype :: Parser Type
btype = do
  t  <- atype
  ts <- many atype
  pure (foldl' tapp t ts)
  where
    tapp f x = TApp (joinSpan (typeSpan f) (typeSpan x)) f x

atype :: Parser Type
atype = withSpan (MP.choice [var, con, parens, listT, row]) <?> "type"
  where
    var    = flip TVar . Name <$> varId
    con    = flip TCon . Name <$> conId
    listT  = flip TList <$> (punct '[' *> typeP <* punct ']')
    row    = punct '{' *> (closed <|> labels)
    closed = (\s -> TRow s [] Nothing) <$ punct '}'
    labels = do
      ls   <- sepBy1 (withSpan con) (punct ',')
      rest <- optional (reservedOp "|" *> withSpan var)
      punct '}'
      pure (\s -> TRow s ls rest)
    parens = do
      ts <- punct '(' *> sepBy typeP (punct ',') <* punct ')'
      pure $ case ts of
        [t] -> const t
        _   -> flip TTuple ts

-- * Patterns

-- | A full pattern: constructor applications joined by constructor operators.
pat :: Parser Pat
pat = withSpan $ do
  p0   <- conAppPat
  rest <- many ((,) <$> conOp <*> conAppPat)
  pure $ case rest of
    [] -> const p0
    _  -> \s -> POpSeq s (OpOperand p0 : concatMap (\(o, p) -> [o, OpOperand p]) rest)
  where
    conOp = withSpan $ do
      n <- Name <$> (conSym <|> backtick conId)
      pure (\s -> OpOperator s n)

-- | A constructor applied to arguments, or an atomic pattern.
conAppPat :: Parser Pat
conAppPat = conApp <|> apat
  where
    conApp = withSpan $ do
      n    <- Name <$> conId
      args <- many apat
      pure (\s -> PCon s n args)

-- | An atomic pattern: one that never needs parentheses as an argument.
apat :: Parser Pat
apat = withSpan (MP.choice [wild, var, con, lit, parens, listP]) <?> "pattern"
  where
    wild   = PWild <$ keyword "_"
    var    = flip PVar . Name <$> varId
    con    = (\n s -> PCon s (Name n) []) <$> conId
    lit    = flip PLit <$> literal
    listP  = flip PList <$> (punct '[' *> sepBy pat (punct ',') <* punct ']')
    parens = do
      ps <- punct '(' *> sepBy pat (punct ',') <* punct ')'
      pure $ case ps of
        [p] -> const p
        _   -> flip PTuple ps

-- * Expressions

expr :: Parser Expr
expr = exprWith typeP

-- | An expression, using @ann@ to parse the type of any annotation that isn't
-- closed off by brackets or a keyword.
exprWith :: Parser Type -> Parser Expr
exprWith ann = do
  e <- opExpr ann
  option e $ do
    reservedOp ":"
    t <- ann
    pure (EAnn (joinSpan (exprSpan e) (typeSpan t)) e t)

-- | A flat operator sequence; a single operand is returned as itself.
opExpr :: Parser Type -> Parser Expr
opExpr ann = withSpan $ do
  e0   <- operand
  rest <- many ((:) <$> operatorItem <*> operand)
  pure $ case e0 <> concat rest of
    [OpOperand e] -> const e
    items         -> \s -> EOpSeq s items
  where
    operand = do
      neg <- optional (withSpan (OpNegate <$ minus))
      e   <- lexp ann
      pure (maybe [] pure neg <> [OpOperand e])
    minus = lexeme (try (MP.single '-' <* MP.notFollowedBy (MP.satisfy isSymbolChar)))
    operatorItem = withSpan $ do
      n <- Name <$> (varSym <|> conSym <|> backtick (varId <|> conId))
      pure (\s -> OpOperator s n)

lexp :: Parser Type -> Parser Expr
lexp ann = MP.choice [lambda, letE, ifE, caseE, doE, fexp]
  where
    doE = withSpan $ do
      keyword "do"
      stmts <- block stmt
      case reverse stmts of
        []            -> fail "empty do block"
        SExpr _ _ : _ -> pure (\sp -> desugarDo sp stmts)
        _             -> fail "the last statement of a do block must be an expression"
    stmt = MP.choice [letStmt, bindStmt, exprStmt]
    letStmt = try . withSpan $ do
      keyword "let"
      ds <- groupClauses <$> block localDecl
      MP.notFollowedBy (keyword "in")
      pure (`SLet` ds)
    bindStmt = withSpan $ do
      p <- try (pat <* reservedOp "<-")
      e <- exprWith ann
      pure (\sp -> SBind sp p e)
    exprStmt = withSpan $ do
      e <- exprWith ann
      pure (`SExpr` e)
    lambda = withSpan $ do
      reservedOp "\\"
      ps <- some apat
      reservedOp "->"
      body <- exprWith ann
      pure (\s -> ELam s ps body)
    letE = withSpan $ do
      keyword "let"
      ds <- groupClauses <$> block localDecl
      keyword "in"
      body <- exprWith ann
      pure (\s -> ELet s ds body)
    ifE = withSpan $ do
      keyword "if"
      c <- expr
      keyword "then"
      t <- expr
      keyword "else"
      e <- exprWith ann
      pure (\s -> EIf s c t e)
    caseE = withSpan $ do
      keyword "case"
      scrut <- expr
      keyword "of"
      alts <- block caseAlt
      pure (\s -> ECase s scrut alts)
    caseAlt = withSpan $ do
      p <- pat
      r <- rhs btype (reservedOp "->")
      pure (\s -> CaseAlt s p r)

-- | One statement of a @do@ block.
data Stmt
  = SBind Span Pat Expr
  | SLet Span [Decl]
  | SExpr Span Expr

-- | @do@ without the sugar: @e; rest@ is @bindEff e (\_ -> rest)@, @p <- e;
-- rest@ is @bindEff e (\p -> rest)@ and @let ds; rest@ is @let ds in rest@.
-- The last statement is the result. Until the language has classes this is
-- specific to the effect type; the name is the prelude's, whatever the
-- program defines.
desugarDo :: Span -> [Stmt] -> Expr
desugarDo whole = go
  where
    go = \case
      [SExpr _ e]      -> e
      SExpr s e : rest -> bindE s e (ELam s [PWild s] (go rest))
      SBind s p e : rest -> bindE s e (ELam s [p] (go rest))
      SLet s ds : rest -> ELet s ds (go rest)
      _                -> ETuple whole []  -- unreachable: the parser checks the last statement
    bindE s m k = EApp s (EApp s (EVar s (Global preludeModule "bindEff")) m) k

-- | Function application.
fexp :: Parser Expr
fexp = do
  f    <- aexp
  args <- many aexp
  pure (foldl' eapp f args)
  where
    eapp f x = EApp (joinSpan (exprSpan f) (exprSpan x)) f x

aexp :: Parser Expr
aexp = withSpan (MP.choice [var, con, lit, parens, listE]) <?> "expression"
  where
    var  = flip EVar . Name <$> varId
    con  = flip ECon . Name <$> conId
    lit  = flip ELit <$> literal
    listE = flip EList <$> (punct '[' *> sepBy expr (punct ',') <* punct ']')
    parens = do
      punct '('
      opRef <|> tupleOrParens
    -- (+), (::), (-): an operator used as a value
    opRef = try $ do
      n <- Name <$> (varSym <|> conSym)
      punct ')'
      pure (\s -> if isConName n then ECon s n else EVar s n)
    tupleOrParens = do
      es <- sepBy expr (punct ',') <* punct ')'
      pure $ case es of
        [e] -> const e
        _   -> flip ETuple es

literal :: Parser Literal
literal = MP.choice
  [ LInt    <$> integer
  , LChar   <$> charLiteral
  , LString <$> stringLiteral
  ]
