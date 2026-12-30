{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The parser in the language itself (@compiler/Parser.prim@), compared with the one of the
-- Haskell compiler: both have to accept the same sources, and make the same trees of them.
module Primordial.SelfHosted.ParserSpec
  ( prop_selfHostedParser
  , prop_selfHostedParserMistakes
  , spec_selfHostedParser
  ) where

import Primordial.Prelude

import Test.Hspec                ( Spec
                                 , describe
                                 , it
                                 , shouldBe
                                 , shouldSatisfy
                                 )
import Test.QuickCheck           ( Gen
                                 , Property
                                 , choose
                                 , conjoin
                                 , counterexample
                                 , elements
                                 , forAll
                                 , ioProperty
                                 , property
                                 , tabulate
                                 , vectorOf
                                 , withMaxSuccess
                                 )

import qualified Data.Text as T

import Primordial.SelfHosted.Run ( allSources
                                 , applied
                                 )
import Primordial.SelfHosted.Shown ( difference
                                   , shown
                                   )
import Primordial.Syntax         ( parseFlatModules )
import Primordial.Syntax.AST
import Primordial.Syntax.Gen     ( genModule )
import Primordial.Syntax.Parser  ( tokenSpans )
import Primordial.Syntax.Pretty  ( renderModule )

-- * Comparing

-- | What the parser in the language makes of each source: a tree or an error, each after a word.
parsed :: [Text] -> IO (Either Text [Text])
parsed = applied ["Lexer", "Syntax", "Parser"]
  [ "import Lexer (Place(..))", "import Parser (ParseError(..), parseModules)"
  , "outcome : String -> String"
  , "outcome s = case parseModules s of"
  , "  Ok ms -> \"tree \" <> show ms"
  , "  Err (ParseError (Place l k) message) -> \"error \" <> showInt l <> \":\" <> showInt k <> \" \" <> message" ]
  "outcome"

-- | The tree that the Haskell compiler makes, unless there is an error.
expected :: Text -> Maybe Text
expected src = ("tree " <>) . shown . toList <$> hush (parseFlatModules "t" src)

-- | Whether both parsers agree about all of these.
agree :: [Text] -> IO Property
agree sources = do
  found <- parsed sources
  pure $ case found of
    Left e   -> counterexample (cs e) (property False)
    Right fs -> conjoin $ counterexample "wrong number of results" (length fs == length sources) :
      [ counterexample (cs (s <> "\n" <> difference f (fromMaybe "an error" e))) (maybe ("error " `T.isPrefixOf` f) (== f) e)
      | (s, f) <- zip sources fs, let e = expected s ]

prop_selfHostedParser :: Property
prop_selfHostedParser = withMaxSuccess 3 . forAll (map renderModule <$> vectorOf 40 genModule) $
  ioProperty . agree

-- | Most of these are wrong, but not all.
prop_selfHostedParserMistakes :: Property
prop_selfHostedParserMistakes = withMaxSuccess 3 . ioProperty $ do
  ours <- allSources
  pure . forAll ((<>) <$> traverse mistaken ours <*> vectorOf 150 (genModule >>= mistaken . renderModule)) $ \sources ->
    ioProperty $ do
      let right = length (filter (isJust . expected) sources)
      result <- agree sources
      pure (tabulate "accepted" [show (right * 10 `div` length sources) <> "0%"] result)

-- | A source with a token that is missing, doubled, or swapped with another, or a line that is
-- indented differently.
mistaken :: Text -> Gen Text
mistaken src = case tokenSpans "t" src of
  Right spans@(_ : _) -> do
    i <- choose (0, length spans - 1)
    j <- choose (0, length spans - 1)
    let a     = spans `at` min i j
        b     = spans `at` max i j
        token = spans `at` i
    elements
      [ before token <> after token
      , before token <> slice token <> " " <> slice token <> after token
      , if i == j then src else before a <> slice b <> between a b <> slice a <> after b
      , before (startOfLine token) <> " " <> after (startOfLine token)
      , before (startOfLine token) <> T.drop 1 (after (startOfLine token)) ]
  _ -> pure src
  where
    ls = T.splitOn "\n" src
    at xs k = fromMaybe (Span (Pos 1 1) (Pos 1 1)) (xs `atMay` k)
    offset (Pos l k) = sum (map ((+ 1) . T.length) (take (l - 1) ls)) + k - 1
    before (Span s _) = T.take (offset s) src
    after (Span _ e) = T.drop (offset e) src
    slice (Span s e) = T.take (offset e - offset s) (T.drop (offset s) src)
    between (Span _ s) (Span e _) = slice (Span s e)
    startOfLine (Span (Pos l _) _) = Span (Pos l 1) (Pos l 1)

spec_selfHostedParser :: Spec
spec_selfHostedParser = describe "the parser in the language itself" $ do
  it "makes the same trees as the Haskell compiler of all of our sources" $ do
    sources <- allSources
    length sources `shouldSatisfy` (> 8)
    found <- parsed sources
    let wrong fs = [ difference f (fromMaybe "an error" e) | (f, e) <- zip fs (map expected sources), Just f /= e ]
    map (\fs -> (length fs, wrong fs)) found `shouldBe` Right (length sources, [])

  it "says what is wrong and where" $ do
    let cases =
          [ ("f x = \n", "1:6 expected an expression, but the text ends here")
          , ("f x = (1, 2\ng = 3\n", "2:1 expected ')', but 'g' is not indented enough to belong to this")
          , ("x = do\n  y <- z\n", "2:9 the last statement of a do block has to be an expression")
          , ("data t = A\n", "1:6 expected a name that begins with a capital letter, but found 't'")
          , ("module A where\n", "1:10 a module has to say what it exports: module A (...) where")
          , ("module A.B () where\n", "1:8 the name of a module is a single word")
          , ("x = 1\n  module A () where\n", "2:3 the header of a module has to begin at the left margin")
          , ("infixl 10 +\n", "1:8 the precedence of an operator is between 0 and 9")
          , ("x = 1 2 =\n", "1:9 unexpected '='")
          , ("x = \"ab\n", "1:5 this string has no end on its line")
          , ("f 1 + = 2\n", "1:5 expected '=', but found '+'")
          , ("x = let y = 1\nz = 2\n", "2:1 expected 'in', but 'z' is not indented enough to belong to this") ]
    found <- parsed (map fst cases)
    found `shouldBe` Right (map (("error " <>) . snd) cases)

  it "copes with long and nested input in the stack of a browser" $ do
    let sources =
          -- Applications are nested in the tree, and showing that takes stack, too.
          [ T.replicate 5000 "f 1 = 1\n", "x = f" <> T.replicate 300 " 1", "x = 1" <> T.replicate 5000 " + 1"
          , "x = [1" <> T.replicate 5000 ", 1" <> "]", "x = do\n" <> T.replicate 5000 "  y\n"
          , "x = " <> T.replicate 150 "(" <> "1" <> T.replicate 150 ")" ]
    found <- parsed sources
    map (\fs -> [ difference f e | (f, Just e) <- zip fs (map expected sources), f /= e ]) found `shouldBe` Right []
    map length found `shouldBe` Right (length sources)
