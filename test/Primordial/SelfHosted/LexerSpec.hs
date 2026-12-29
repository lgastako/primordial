{-# OPTIONS_GHC -freduction-depth=1000 #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications  #-}

-- | The lexer in the language itself (@compiler/Lexer.prim@), compared with the one of the
-- Haskell compiler: with the tokens that a source was really parsed as.
module Primordial.SelfHosted.LexerSpec
  ( prop_selfHostedLexer
  , spec_selfHostedLexer
  ) where

import Primordial.Prelude

import Control.Lens              ( toListOf )
import Data.Generics.Product     ( types )
import System.Directory          ( listDirectory )
import System.FilePath           ( takeExtension
                                 , (</>)
                                 )
import Test.Hspec                ( Spec
                                 , describe
                                 , it
                                 , shouldBe
                                 , shouldSatisfy
                                 )
import Test.QuickCheck           ( Property
                                 , counterexample
                                 , forAll
                                 , ioProperty
                                 , property
                                 , vectorOf
                                 , withMaxSuccess
                                 )

import qualified Data.Char as C
import qualified Data.Set  as Set
import qualified Data.Text as T
import qualified Numeric   as N

import Primordial.Run            ( runMainInStack )
import Primordial.Syntax         ( parseFlatModules )
import Primordial.Syntax.AST
import Primordial.Syntax.Gen     ( genModule )
import Primordial.Syntax.Lexer   ( reservedOps
                                 , reservedWords
                                 )
import Primordial.Syntax.Parser  ( tokenSpans )
import Primordial.Syntax.Pretty  ( renderModule )

-- | What the lexer in the language makes of each source, one token on each line. The stack is as
-- small as in a browser.
lexed :: [Text] -> IO (Either Text [Text])
lexed sources = do
  modules <- traverse readFile ["compiler/Lexer.prim", "compiler/ShowTokens.prim"]
  let program = T.unlines $
        [ "import Lexer (lex)", "import ShowTokens (showTokens)", "main : String"
        , "main = intercalate \"\\n;\\n\" (map (\\s -> showTokens (lex s)) sources)"
        , "sources : [String]"
        , "sources = [" <> T.intercalate ", " (map quoted sources) <> "]" ] <> modules
  shown <- runMainInStack 1 program
  pure $ do
    -- It is shown as a literal of JavaScript, which is one of Haskell if there is only ASCII in it.
    text <- note "not a string" . readMaybe . T.unpack =<< shown
    pure (map T.strip (T.splitOn "\n;\n" (T.pack text <> "\n")))

-- | A string literal, with nothing in it but ASCII.
quoted :: Text -> Text
quoted s = "\"" <> T.concatMap escaped s <> "\""
  where
    escaped c
      | c == '"' || c == '\\'            = T.pack ['\\', c]
      | C.isAscii c && not (C.isControl c) = T.singleton c
      | otherwise                        = "\\u{" <> cs (N.showHex (C.ord c) "") <> "}"

-- | The tokens that the Haskell compiler reads, in the same form.
expected :: Text -> Either Text [Text]
expected src = do
  spans <- first show (tokenSpans "t" src)
  ms    <- first show (parseFlatModules "t" src)
  pure (go False (toListOf (types @Literal) ms) [ (s, slice s) | s <- spans ])
  where
    ls = T.lines src

    go _ _ [] = []
    go fixity literals ((s, t) : rest) = case T.uncons t of
      Just (c, _)
        -- The number in a fixity declaration isn't a literal in the tree.
        | C.isDigit c, fixity -> line s ("number " <> t) : go False literals rest
        | C.isDigit c || c == '"' || c == '\'' -> case literals of
            l : more -> line s (literal l) : go False more rest
            []       -> [line s "a literal that isn't in the tree"]
      _ -> line s (kind t <> " " <> t) : go (t `elem` ["infix", "infixl", "infixr"]) literals rest

    line (Span a b) what = place a <> " " <> place b <> " " <> what
    place :: Pos -> Text
    place (Pos l k) = show l <> ":" <> show k

    literal :: Literal -> Text
    literal = \case
      LInt n    -> "number " <> show n
      LChar c   -> "character " <> show (C.ord c)
      LString s -> T.unwords ("text" : map (show . C.ord) (T.unpack s))

    -- What is between two columns of a line, which may have tabs in it.
    slice (Span (Pos l a) (Pos _ b)) =
      T.pack [ c | (c, k) <- columns (fromMaybe "" (ls `atMay` (l - 1))), k >= a, k < b ]
    columns t = zip (T.unpack t) (scanl next 1 (T.unpack t))
    next k c = if c == '\t' then ((k - 1) `div` 8 + 1) * 8 + 1 else k + 1

    kind, named :: Text -> Text
    kind t
      | t `Set.member` reservedWords = "keyword"
      | t `Set.member` reservedOps || t `elem` ["(", ")", "[", "]", "{", "}", ",", "`"] = "symbol"
      | otherwise = case T.uncons t of
          Just ('.', r) | T.any C.isAlpha r -> "field"
          Just (c, _) | C.isAsciiUpper c    -> named (afterModule t)
          _                                 -> named t
    named t = case T.uncons t of
      Just (c, _) | C.isAsciiUpper c             -> "constructor"
                  | C.isAsciiLower c || c == '_' -> "variable"
      _                                          -> "operator"
    afterModule t = case T.breakOn "." t of
      (_, r) | T.length r > 1 -> T.drop 1 r
      _                       -> t

-- | The first line that differs, if the tokens aren't the same.
difference :: [Text] -> [Text] -> Maybe (Maybe Text, Maybe Text)
difference (a : as) (b : bs) | a == b = difference as bs
difference [] [] = Nothing
difference as bs = Just (head as, head bs)

prop_selfHostedLexer :: Property
prop_selfHostedLexer = withMaxSuccess 4 . forAll (vectorOf 40 genModule) $ \ms -> ioProperty $ do
  let sources = map renderModule ms
  found <- lexed sources
  pure $ case (found, traverse expected sources) of
    (Right fs, Right es) | length fs == length es ->
      let wrong = [ (s, d) | (s, (f, e)) <- zip sources (zip fs es), Just d <- [difference (T.lines f) e] ]
      in counterexample (cs (T.unlines [ s <> "\n" <> show d | (s, d) <- take 1 wrong ])) (null wrong)
    (f, e) -> counterexample (show (void f, void e)) (property False)

spec_selfHostedLexer :: Spec
spec_selfHostedLexer = describe "the lexer in the language itself" $ do
  it "reads the same tokens as the Haskell compiler in all of our sources" $ do
    files <- concat <$> for ["compiler", "examples", "prelude"] (\dir ->
      map (dir </>) . filter ((== ".prim") . takeExtension) <$> listDirectory dir)
    length files `shouldSatisfy` (> 8)
    sources <- traverse readFile files
    found   <- lexed sources
    map (map T.lines) found `shouldBe` traverse expected sources

  it "reads the same tokens in unusual but correct sources" $ do
    let sources =
          [ "x = f . g\ny = m.text.size + (f x).g + Shapes.m.text\nz = Just.f\nw = a Shapes.<+> b `S.op` c\n"
          , "x = y\n  where\n\ty = 1\n", "x = let a = '\t'\n\tb = \"\t\"\t+ 1\n    in a\n"
          , "x = a --> b -- c\n--- d\n  --| 1 S.. 2\n", "x = 1 {- {- \" -} {-} -} -} + 2--\n"
          , "x = \\_ -> \\y -> -1 - -y\n", "x = 0xFf + 0X1 + 007 + 9223372036854775807\n"
          , "x = ['\\'', '\"', '\\u{1F600}', '\\\\', '\\0'] ++ \"\\\"'\\n\\u{0}\246\128512\"\r\n"
          , "of' _x x' = x'.of' + Of\n", "f (F { a, b = 1 }) = f { a = b }.a\n", "" ]
    found <- lexed sources
    map (map T.lines) found `shouldBe` traverse expected sources

  it "says what is wrong and where, as the last token" $ do
    let cases =
          [ ("x = \"ab\ny", "1:5 1:5 wrong this string has no end on its line")
          , ("x = \"a\\q\"", "1:7 1:7 wrong unknown escape; there are \\n \\t \\r \\0 \\\\ \\\" \\' and \\u{...}")
          , ("'\\u{D800}'", "1:2 1:2 wrong \\u{...} is not a Unicode scalar value")
          , ("'\\u{}'", "1:2 1:2 wrong \\u{...} is not a Unicode scalar value")
          , ("'\\u{ffffffffffffffffffff}'", "1:2 1:2 wrong \\u{...} is not a Unicode scalar value")
          , ("'\\u12'", "1:2 1:2 wrong unknown escape; there are \\n \\t \\r \\0 \\\\ \\\" \\' and \\u{...}")
          , ("'\\u{12'", "1:2 1:2 wrong this should be \\u{...}, with a hexadecimal number")
          , ("''", "1:1 1:1 wrong there is no character between these quotes")
          , ("'ab'", "1:1 1:1 wrong a quote has to follow after one character; strings are in double quotes")
          , ("x\n {- {- -}", "2:2 2:2 wrong this comment has no end")
          , ("12ab", "1:1 1:1 wrong this is neither a number nor a name")
          , ("0x", "1:1 1:1 wrong this is neither a number nor a name")
          , ("9223372036854775809", tooLarge), ("99999999999999999999", tooLarge)
          , ("0x8000000000000001", tooLarge), ("0x18000000000000000", tooLarge)
          , ("gr\246\223e", "1:3 1:3 wrong only ASCII characters can be used here; others can be in strings, characters and comments")
          , ("x\160", "1:2 1:2 wrong only ASCII characters can be used here; others can be in strings, characters and comments")
          , ("a;b", "1:2 1:2 wrong unexpected character ';'")
          , ("A.B.+", "1:4 1:4 wrong the name of a module is a single word") ]
    found <- lexed (map fst cases)
    map (map (lastMay . T.lines)) found `shouldBe` Right (map (Just . snd) cases)

  it "reads the number that is only allowed after a minus sign" $
    lexed ["-9223372036854775808 0x8000000000000000"] >>= (`shouldBe` Right
      ["1:1 1:2 operator -\n1:2 1:21 number -9223372036854775808\n1:22 1:40 number -9223372036854775808"])

  it "copes with long input in the stack of a browser" $ do
    found <- lexed [T.replicate 20000 "ab ", "x" <> T.replicate 20000 "a", T.replicate 20000 " " <> "a", "{-" <> T.replicate 20000 "\n" <> "-}a"]
    map (map (lastMay . T.lines)) found `shouldBe` Right
      [ Just "1:59998 1:60000 variable ab", Just ("1:1 1:20002 variable x" <> T.replicate 20000 "a")
      , Just "1:20001 1:20002 variable a", Just "20001:3 20001:4 variable a" ]
  where
    tooLarge = "1:1 1:1 wrong this number is too large for an Int, which goes up to 9223372036854775807"
