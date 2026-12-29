{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Token-level parsers and the layout (indentation) machinery.
--
-- Layout works like Haskell's, without virtual braces: 'block' parses a
-- sequence of items that all start in the same column, and every token of an
-- item other than its first must be strictly to the right of that column.
-- A token that is not (or a token that can't continue the item, like @in@ or
-- @)@) ends the item, and a token that is not in the block's column ends the
-- block. Every token parser here goes through 'lexeme', which enforces this.
--
-- Columns count code points, with tabs advancing to the next multiple of 8
-- (Haskell's rule). They are computed here rather than taken from megaparsec,
-- whose columns count East Asian wide characters as two (from 9.7 on), so
-- layout would otherwise depend on the library version and disagree with the
-- pretty-printer.
module Primordial.Syntax.Lexer
  ( Parser
  , ParseError
  , runParser
  , runParserNoting
    -- * Layout
  , block
  , unindented
    -- * Positions
  , currentPos
  , withSpan
    -- * Tokens
  , backtick
  , charLiteral
  , conId
  , conSym
  , fieldAccess
  , integer
  , keyword
  , lexeme
  , punct
  , qualified
  , reservedOp
  , sc
  , stringLiteral
  , varId
  , varSym
    -- * Character classes
  , isIdChar
  , isSymbolChar
  , reservedOps
  , reservedWords
  ) where

import Primordial.Prelude hiding ( try )

import Control.Monad.Fail   ( fail )
import Text.Megaparsec      ( ParseErrorBundle
                            , Parsec
                            , atEnd
                            , getOffset
                            , label
                            , notFollowedBy
                            , satisfy
                            , takeWhile1P
                            , takeWhileP
                            , try
                            , (<?>)
                            )
import Text.Megaparsec.Char ( char
                            , char'
                            , string
                            )

import qualified Data.Char                  as C
import qualified Data.Set                   as Set
import qualified Data.Text                  as T
import qualified Data.Vector                as V
import qualified Data.Vector.Unboxed        as VU
import qualified Text.Megaparsec            as MP
import qualified Text.Megaparsec.Char.Lexer as L

import Primordial.Syntax.AST ( Name( Name, Qualified )
                             , Pos( Pos, posColumn )
                             , Span( Span )
                             )

-- | The layout context: the source (for computing positions), the column of
-- the enclosing block's items, and the offset of the current item's first
-- token (which is allowed to sit exactly in that column).
data Env = Env !SourceLines !Int !Int

-- | The offset at which each line starts, and the column of every offset,
-- so a position can be found from an offset. Columns are computed once up
-- front: finding them by scanning the line would make parsing quadratic in
-- line length.
data SourceLines = SourceLines !(V.Vector Int) !(VU.Vector Int)

sourceLines :: Text -> SourceLines
sourceLines src = SourceLines (V.fromList starts) columns
  where
    starts  = scanl (\off l -> off + T.length l + 1) 0 (T.splitOn "\n" src)
    columns = VU.fromListN (T.length src + 1) (scanl advance 1 (T.unpack src))
    advance col c
      | c == '\n' = 1
      | c == '\t' = ((col - 1) `div` 8 + 1) * 8 + 1
      | otherwise = col + 1

-- | The 1-based line and column of an offset (counted in characters).
posAt :: SourceLines -> Int -> Pos
posAt (SourceLines starts columns) off = Pos (i + 1) (columns VU.! off)
  where
    i = lastLineStartingBy 0 (V.length starts - 1)
    -- binary search for the last line starting at or before off
    lastLineStartingBy lo hi
      | lo >= hi  = lo
      | otherwise =
          let mid = (lo + hi + 1) `div` 2
          in if starts V.! mid <= off
               then lastLineStartingBy mid hi
               else lastLineStartingBy lo (mid - 1)

-- | What has been read: the end of the last token (so spans don't include trailing
-- whitespace), and where all of them are, the last one first. Backtracking undoes it, so in
-- the end these are the tokens that the source was really read as.
data Progress = Progress
  { lastEnd :: !Pos
  , noted   :: [Span]
  }

-- | Parsers carry the layout context and their progress.
type Parser = ReaderT Env (StateT Progress (Parsec Void Text))

type ParseError = ParseErrorBundle Text Void

-- | Run a parser over a whole input. Leading whitespace is skipped; trailing
-- input is the caller's business.
runParser :: Parser a -> FilePath -> Text -> Either ParseError a
runParser p file src = fst <$> runParserNoting p file src

-- | The same, and where the tokens are, to compare them with those of another lexer. A qualified
-- name is one token, and so is @.text@ in @m.text@.
runParserNoting :: Parser a -> FilePath -> Text -> Either ParseError (a, [Span])
runParserNoting p file src =
  map (reverse . noted) <$> MP.runParser (runStateT (runReaderT (sc *> p) topEnv) (Progress (Pos 1 1) [])) file src
  where
    topEnv = Env (sourceLines src) 0 (-1)

-- * Layout

-- | Parse a layout block: zero or more items aligned on the column of the
-- first one, which must be to the right of the enclosing block's column.
block :: Parser a -> Parser [a]
block item = do
  Env _ ref _ <- ask
  done        <- atEnd
  col       <- posColumn <$> currentPos
  if done || col <= ref
    then pure []
    else many (itemAt col)
  where
    itemAt col = do
      c    <- posColumn <$> currentPos
      done <- atEnd
      guard (not done && c == col)
      off <- getOffset
      local (\(Env src _ _) -> Env src col off) item

-- | Parse something that has to start at the left margin, with all of its other
-- tokens to the right of that.
unindented :: Parser a -> Parser a
unindented p = do
  col <- posColumn <$> currentPos
  guard (col == 1)
  off <- getOffset
  local (\(Env src _ _) -> Env src col off) p

-- | Fail (without consuming) if the next token can't continue the current
-- layout item.
checkIndent :: Parser ()
checkIndent = do
  Env _ ref itemStart <- ask
  off <- getOffset
  col <- posColumn <$> currentPos
  unless (col > ref || off == itemStart) $
    fail "token is not indented enough to continue the enclosing block"

-- * Positions

currentPos :: Parser Pos
currentPos = do
  Env src _ _ <- ask
  posAt src <$> getOffset

-- | Run a parser that builds a node from its span, and give it the span from
-- its first token to the end of its last.
withSpan :: Parser (Span -> a) -> Parser a
withSpan p = do
  start <- currentPos
  f     <- p
  end   <- gets lastEnd
  pure (f (Span start end))

-- * Tokens

-- | Skip whitespace and comments: @-- line@ and nested @{- block -}@. Whitespace is spaces,
-- tabs and line breaks. No token starts with a character outside of ASCII, so it is an error if
-- one comes next.
sc :: Parser ()
sc = do
  L.space (void (takeWhile1P Nothing (`elem` (" \t\r\n" :: [Char])))) lineComment (L.skipBlockCommentNested "{-" "-}")
  next <- T.uncons <$> MP.getInput
  for_ next $ \(c, _) -> unless (C.isAscii c) $
    fail "only ASCII characters can be used here; others can be in strings, characters and comments"
  where
    -- A run of two or more dashes starts a comment only if it isn't part of a
    -- longer operator such as @-->@.
    lineComment = do
      try $ do
        _ <- string "--"
        _ <- takeWhileP Nothing (== '-')
        notFollowedBy (satisfy isSymbolChar)
      void (takeWhileP Nothing (/= '\n'))

-- | Every token goes through here: check layout, parse, remember where the
-- token ended, skip trailing whitespace.
lexeme :: Parser a -> Parser a
lexeme p = do
  checkIndent
  start <- currentPos
  x     <- p
  end   <- currentPos
  modify (\done -> Progress end (Span start end : noted done))
  sc
  pure x

-- | Have the last token start here instead, because it includes what is before it.
startingAt :: Pos -> Parser ()
startingAt start = modify $ \done -> case noted done of
  Span _ end : rest -> done { noted = Span start end : rest }
  []                -> done

keyword :: Text -> Parser ()
keyword w = label (cs ("'" <> w <> "'")) . lexeme . try $
  void (string w) <* notFollowedBy (satisfy isIdChar)

reservedOp :: Text -> Parser ()
reservedOp o = label (cs ("'" <> o <> "'")) . lexeme . try $
  void (string o) <* notFollowedBy (satisfy isSymbolChar)

-- | Single-character punctuation: @( ) [ ] { } ,@ and backtick.
punct :: Char -> Parser ()
punct c = lexeme (void (char c)) <?> ['\'', c, '\'']

-- | An infix use of an identifier: @`div`@, @`Cons`@.
backtick :: Parser a -> Parser a
backtick p = punct '`' *> p <* punct '`'

varId :: Parser Text
varId = lexeme (try (ident (\c -> C.isAsciiLower c || c == '_'))) <?> "identifier"

-- | Not the @S@ of the operator @S.<+>@: in @x S.<+> y@ that isn't an operand.
conId :: Parser Text
conId = lexeme (try (ident C.isAsciiUpper <* notFollowedBy (char '.' *> operator (const True)))) <?> "constructor"

-- | The @.text@ of @m.text@: there are no spaces around the dot, so @f . g@ is a
-- composition.
fieldAccess :: Parser Text
fieldAccess = do
  end   <- gets lastEnd
  start <- currentPos
  guard (end == start)
  try (char '.' *> varId) <* startingAt start

ident :: (Char -> Bool) -> Parser Text
ident firstOk = do
  c    <- satisfy firstOk
  rest <- takeWhileP Nothing isIdChar
  let t = T.cons c rest
  when (t `Set.member` reservedWords) $
    fail ("'" <> cs t <> "' is a reserved word")
  pure t

-- | A name, also with a module before it: @area@ or @Shapes.area@, @<+>@ or
-- @Shapes.<+>@. There are no spaces around that dot, so @Just . f@ is a
-- composition. The argument is one of the parsers for names around here.
qualified :: Parser Text -> Parser Name
qualified p = do
  -- Most operands have no module, so look before trying: this keeps parsing fast.
  input <- MP.getInput
  start <- currentPos
  if startsWithModule input
    then try (Qualified <$> prefix <*> p <* startingAt start) <|> Name <$> p
    else Name <$> p
  where
    prefix = checkIndent *> ident C.isAsciiUpper <* char '.'
    startsWithModule t = case T.uncons t of
      Just (c, rest) -> C.isAsciiUpper c && "." `T.isPrefixOf` T.dropWhile isIdChar rest
      Nothing        -> False

-- | A variable operator: symbol characters, not starting with @:@.
varSym :: Parser Text
varSym = lexeme (try (operator (not . T.isPrefixOf ":"))) <?> "operator"

-- | A constructor operator: symbol characters starting with @:@, such as
-- @::@ or @:+@ (but not @:@ alone, which is reserved).
conSym :: Parser Text
conSym = lexeme (try (operator (T.isPrefixOf ":"))) <?> "constructor operator"

operator :: (Text -> Bool) -> Parser Text
operator ok = do
  o <- takeWhile1P Nothing isSymbolChar
  when (o `Set.member` reservedOps || not (ok o)) $
    fail ("'" <> cs o <> "' is not usable as an operator here")
  pure o

integer :: Parser Integer
integer = lexeme (try p) <?> "integer"
  where
    p = (hex <|> L.decimal) <* notFollowedBy (satisfy isIdChar)
    hex = try (char '0' *> char' 'x') *> L.hexadecimal

charLiteral :: Parser Char
charLiteral = lexeme p <?> "character literal"
  where
    p = char '\'' *> litChar '\'' <* char '\''

stringLiteral :: Parser Text
stringLiteral = lexeme p <?> "string literal"
  where
    p = T.pack <$> (char '"' *> many (litChar '"') <* char '"')

-- | One character inside a literal delimited by @quote@. Escapes: @\\n \\t
-- \\r \\0 \\\\ \\\" \\'@ and @\\u{hex}@ for any Unicode scalar value.
litChar :: Char -> Parser Char
litChar quote = escape <|> satisfy plain
  where
    plain c = c /= quote && c /= '\\' && c /= '\n'
    escape = char '\\' *> MP.choice
      [ '\n' <$ char 'n'
      , '\t' <$ char 't'
      , '\r' <$ char 'r'
      , '\0' <$ char '0'
      , '\\' <$ char '\\'
      , '"'  <$ char '"'
      , '\'' <$ char '\''
      , unicode
      ] <?> "escape sequence"
    unicode = do
      _ <- char 'u' *> char '{'
      n <- L.hexadecimal :: Parser Integer
      _ <- char '}'
      when (n > 0x10FFFF || (n >= 0xD800 && n <= 0xDFFF)) $
        fail "\\u{...} is not a Unicode scalar value"
      pure (C.chr (fromIntegral n))

-- * Character classes

-- | Names are ASCII only, so that two that look the same are the same.
isIdChar :: Char -> Bool
isIdChar c = C.isAsciiLower c || C.isAsciiUpper c || C.isDigit c || c == '_' || c == '\''

isSymbolChar :: Char -> Bool
isSymbolChar c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: [Char])

reservedWords :: Set Text
reservedWords = Set.fromList
  [ "_", "case", "class", "data", "deriving", "do", "else", "if", "import"
  , "in", "infix", "infixl", "infixr", "instance", "let", "module"
  , "newtype", "of", "then", "type", "where"
  ]

-- | Symbol sequences with fixed meanings. Unlike Haskell, @:@ is the type
-- annotation ("has type") and @::@ is not reserved: it is the list
-- constructor operator.
reservedOps :: Set Text
reservedOps = Set.fromList
  [ "..", ":", "=", "\\", "|", "<-", "->", "@", "~", "=>" ]
