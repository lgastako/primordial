{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The surface-syntax parser. Produces unresolved operator sequences
-- ('EOpSeq', 'POpSeq'); see "Primordial.Syntax.Fixity".
--
-- Grammar sketch (layout blocks marked @{ }@; @::=@ here is grammar notation,
-- not the cons operator):
--
-- > program ::= [header] body (header body)*
-- > header  ::= 'module' Con list 'where'
-- > body    ::= { import } { topdecl }
-- > import  ::= 'import' Con ['as' Con] [['hiding'] list]
-- > list    ::= '(' [entity (',' entity)*] ')'
-- > entity  ::= var | '(' op ')' | Con ['(' '..' ')']
-- > topdecl ::= 'data' Con param* ['=' condecl ('|' condecl)*] ['deriving' classes]
-- >           | 'type' Con param* '=' type
-- >           | 'class' [context] Con var ['where' { decl }]
-- >           | 'instance' [context] Con atype ['where' { decl }]
-- >           | decl
-- > classes ::= Con | '(' [Con (',' Con)*] ')'
-- > context ::= (Con atype | '(' Con atype (',' Con atype)* ')') '=>'
-- > sigtype ::= [context] type
-- > param   ::= var | '{' var '}'
-- > condecl ::= btype conop btype | Con atype* | Con '{' fields (',' fields)* '}'
-- > fields  ::= var (',' var)* ':' type
-- > decl    ::= fixity | var (',' var)* ':' sigtype | lhs rhs('=')
-- > atype   ::= var | Con | '(' [type (',' type)*] ')' | '[' type ']'
-- >           | '{' [Con (',' Con)* ['|' var]] '}'
-- > lhs     ::= var apat* | pat10 varop pat10
-- > rhs(s)  ::= (s exp | ('|' exp s exp)+) ['where' { decl }]
-- > exp     ::= opseq [':' sigtype]
-- > opseq   ::= ['-'] lexp (op ['-'] lexp)*
-- > lexp    ::= '\' apat+ '->' exp | 'let' { decl } 'in' exp
-- >           | 'if' exp 'then' exp 'else' exp | 'case' exp 'of' { alt }
-- >           | 'do' { stmt }
-- >           | aexp+
-- > aexp    ::= atom ('.' var | record(exp))*
-- > atom    ::= var | Con [record(exp)] | literal | '(' ... ')' | '[' ... ']'
-- > record(x) ::= '{' var ['=' x] (',' var ['=' x])* '}'
-- > alt     ::= pat rhs('->')
-- > stmt    ::= pat '<-' exp | 'let' { decl } | exp
--
-- Where a name is used rather than defined, it can have a module before it:
-- @Shapes.area@, @Shapes.Shape@, @x Shapes.<+> y@. In an expression, a dot without spaces
-- after anything else is the access to a field: @m.text@.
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
  , parseModules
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

-- | A text that is one module.
parseModule :: FilePath -> Text -> Either ParseError Module
parseModule = runParser (moduleP <* eof)

-- | A text with any number of modules, of which only the first can be without a
-- header. There is always a first one, although it may be empty.
parseModules :: FilePath -> Text -> Either ParseError (NonEmpty Module)
parseModules = runParser ((:|) <$> moduleP <*> many (headerP >>= bodyP . Just) <* eof)

parseExpr :: FilePath -> Text -> Either ParseError Expr
parseExpr = runParser (expr <* eof)

parsePat :: FilePath -> Text -> Either ParseError Pat
parsePat = runParser (pat <* eof)

parseType :: FilePath -> Text -> Either ParseError Type
parseType = runParser (typeP <* eof)

-- * Declarations

moduleP :: Parser Module
moduleP = optional headerP >>= bodyP

bodyP :: Maybe Header -> Parser Module
bodyP header = Module header <$> block importDecl <*> (groupClauses <$> block topDecl)

-- | Headers start at the left margin and nothing else of them does, so that programs
-- that edit source can find modules by looking at lines.
headerP :: Parser Header
headerP = unindented . withSpan $ do
  keyword "module"
  n     <- moduleId
  items <- entities <|> fail ("a module has to say what it exports: module " <> cs n <> " (...) where")
  keyword "where"
  pure (\s -> Header s n items)

importDecl :: Parser Import
importDecl = withSpan $ do
  keyword "import"
  n     <- moduleId
  alias <- optional (keyword "as" *> conId)
  items <- Hiding <$> (keyword "hiding" *> entities) <|> Openly <$> option [] entities
  pure (\s -> Import s n alias items)

moduleId :: Parser Text
moduleId = conId <* (void (lexeme (MP.single '.')) *> fail "the name of a module is a single word" <|> pass)

entities :: Parser [Entity]
entities = punct '(' *> sepBy (withSpan (valueE <|> conE)) (punct ',') <* punct ')'
  where
    valueE = do
      n <- varName <|> Name <$> try (punct '(' *> conSym <* punct ')')
      pure (\s -> Entity s n False)
    conE = do
      n        <- Name <$> conId
      withCons <- option False (True <$ (punct '(' *> reservedOp ".." <* punct ')'))
      pure (\s -> Entity s n withCons)

topDecl :: Parser Decl
topDecl = dataDecl <|> typeDecl <|> classDecl <|> instanceDecl <|> localDecl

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
  vs   <- many typeParam
  cons <- option [] (reservedOp "=" *> sepBy1 conDecl (reservedOp "|"))
  ds   <- option [] (keyword "deriving" *> (someClasses <|> pure <$> oneClass))
  pure (\s -> DData s n vs cons ds)
  where
    someClasses = punct '(' *> sepBy oneClass (punct ',') <* punct ')'
    oneClass    = withSpan (flip (,) <$> qualified conId)
    conDecl = withSpan (try infixCon <|> prefixCon)
    infixCon = do
      l <- btype
      n <- Name <$> (conSym <|> backtick conId)
      r <- btype
      pure (\s -> ConDecl s n [] [l, r])
    prefixCon = do
      n         <- Name <$> conId
      (fs, ts)  <- unzip <$> fields <|> (,) [] <$> many atype
      pure (\s -> ConDecl s n fs ts)
    -- Braces can also be a row of effects, which starts with a constructor.
    fields = try (punct '{' *> MP.lookAhead varId) *> (concat <$> sepBy1 sameType (punct ',')) <* punct '}'
    sameType = do
      ns <- sepBy1 (Name <$> varId) (punct ',')
      reservedOp ":"
      t  <- typeP
      pure [ (n, t) | n <- ns ]

typeDecl :: Parser Decl
typeDecl = withSpan $ do
  keyword "type"
  n  <- Name <$> conId
  vs <- many typeParam
  reservedOp "="
  t <- typeP
  pure (\s -> DType s n vs t)

classDecl :: Parser Decl
classDecl = withSpan $ do
  keyword "class"
  ctx <- context
  n   <- Name <$> conId
  v   <- Name <$> varId
  ds  <- members
  pure (\s -> DClass s ctx n v ds)

instanceDecl :: Parser Decl
instanceDecl = withSpan $ do
  keyword "instance"
  ctx <- context
  n   <- qualified conId
  t   <- atype
  ds  <- members
  pure (\s -> DInstance s mainModule ctx n t ds)

members :: Parser [Decl]
members = option [] (keyword "where" *> (groupClauses <$> block localDecl))

typeParam :: Parser TypeParam
typeParam = AnyParam <$> var <|> RowParam <$> (punct '{' *> var <* punct '}')
  where
    var = Name <$> varId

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
  t  <- sigTypeP
  pure (\s -> DSig s ns t)

-- | One equation; 'groupClauses' merges equations into functions.
funClause :: Parser Decl
funClause = withSpan $ do
  (n, ps) <- try infixLhs <|> prefixLhs
  r       <- rhs sigTypeP (reservedOp "=")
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

-- | The type of a signature or annotation, which can begin with constraints.
sigTypeP :: Parser Type
sigTypeP = withSpan $ context >>= \case
  []  -> const <$> typeP
  ctx -> (\t s -> TQual s ctx t) <$> typeP

-- | @Eq a =>@ or @(Eq a, Show b) =>@, or nothing.
context :: Parser [Pred]
context = option [] $ do
  ts <- try ((single <|> several) <* reservedOp "=>")
  if null ts then fail "there is no constraint before the '=>'" else pure ts
  where
    single  = pure <$> constraint
    several = punct '(' *> sepBy constraint (punct ',') <* punct ')'
    constraint = withSpan $ do
      n <- qualified conId
      t <- atype
      pure (\s -> Pred s n t)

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
    con    = flip TCon <$> qualified conId
    -- The type constructor of lists by itself is @[]@.
    listT  = maybe (flip TCon (Name "[]")) (flip TList) <$> (punct '[' *> optional typeP <* punct ']')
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
      n <- qualified conSym <|> backtick (qualified conId)
      pure (\s -> OpOperator s n)

-- | A constructor applied to arguments, or an atomic pattern.
conAppPat :: Parser Pat
conAppPat = conApp <|> apat
  where
    conApp = withSpan $ do
      n <- qualified conId
      flip (`PRecord` n) <$> record pat PVar <|> conArgs n
    conArgs n = do
      args <- many apat
      pure (\s -> PCon s n args)

-- | An atomic pattern: one that never needs parentheses as an argument.
apat :: Parser Pat
apat = withSpan (MP.choice [wild, var, con, lit, parens, listP]) <?> "pattern"
  where
    wild   = PWild <$ keyword "_"
    var    = flip PVar . Name <$> varId
    con    = do
      n <- qualified conId
      flip (`PRecord` n) <$> record pat PVar <|> pure (\s -> PCon s n [])
    lit    = flip PLit <$> literal
    listP  = flip PList <$> (punct '[' *> sepBy pat (punct ',') <* punct ']')
    parens = do
      ps <- punct '(' *> sepBy pat (punct ',') <* punct ')'
      pure $ case ps of
        [p] -> const p
        _   -> flip PTuple ps

-- * Expressions

expr :: Parser Expr
expr = exprWith sigTypeP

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
      n <- qualified varSym <|> qualified conSym <|> backtick (qualified varId <|> qualified conId)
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
-- The last statement is the result. Until there is a class for monads this is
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

-- | What follows an operand without being applied to it, @.text@ or @{ text = x }@, is part
-- of it, so @f m { text = x }@ and @f m.text@ have one argument.
aexp :: Parser Expr
aexp = atom >>= postfix
  where
    postfix e = (withSpan (accessed e <|> updated e) >>= postfix) <|> pure e
    accessed e = do
      n <- Name <$> fieldAccess
      pure (\s -> EField (joinSpan (exprSpan e) s) e n [])
    updated e = do
      fs <- record expr EVar
      pure (\s -> EUpdate (joinSpan (exprSpan e) s) e fs [])

-- | The fields of a record in an expression or a pattern. @{ text }@ is short for
-- @{ text = text }@, given how to make a variable.
record :: Parser a -> (Span -> Name -> a) -> Parser [Field a]
record p var = punct '{' *> sepBy1 field (punct ',') <* punct '}'
  where
    field = withSpan $ do
      n <- Name <$> varId
      x <- optional (reservedOp "=" *> p)
      pure (\s -> Field s n (fromMaybe (var s n) x))

atom :: Parser Expr
atom = withSpan (MP.choice [var, con, lit, parens, listE]) <?> "expression"
  where
    var  = flip EVar <$> qualified varId
    con  = do
      n <- qualified conId
      flip (`ERecord` n) <$> record expr EVar <|> pure (`ECon` n)
    lit  = flip ELit <$> literal
    listE = flip EList <$> (punct '[' *> sepBy expr (punct ',') <* punct ']')
    parens = do
      punct '('
      opRef <|> tupleOrParens
    -- (+), (::), (-): an operator used as a value
    opRef = try $ do
      n <- qualified varSym <|> qualified conSym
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
