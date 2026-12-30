{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Operator sequences in the language itself (@compiler/Fixity.prim@), compared with the Haskell
-- compiler: the same trees, and the same errors.
module Primordial.SelfHosted.FixitySpec
  ( prop_selfHostedFixity
  , spec_selfHostedFixity
  ) where

import Primordial.Prelude

import Test.Hspec      ( Spec
                       , describe
                       , it
                       , shouldBe
                       )
import Test.QuickCheck ( Gen
                       , Property
                       , choose
                       , conjoin
                       , counterexample
                       , elements
                       , forAll
                       , frequency
                       , ioProperty
                       , oneof
                       , property
                       , tabulate
                       , vectorOf
                       , withMaxSuccess
                       )

import qualified Data.List       as L
import qualified Data.Map.Strict as Map
import qualified Data.Text       as T

import Primordial.SelfHosted.Run   ( allSources
                                   , applied
                                   )
import Primordial.SelfHosted.Shown ( difference
                                   , shown
                                   )
import Primordial.Syntax           ( parseFlatModules )
import Primordial.Syntax.AST
import Primordial.Syntax.Fixity    ( FixityEnv
                                   , FixityError( FixityError )
                                   , defaultFixities
                                   , resolveModule
                                   )

-- | What the language makes of each source: trees or an error, each after a word. The fixities are
-- those of the operators that the sources import.
arranged :: FixityEnv -> [Text] -> IO (Either Text [Text])
arranged env = applied ["Lexer", "Syntax", "Parser", "Fixity"]
  [ "import Fixity (Fixities, FixityError(..))", "import Map", "import Parser (parseModules)"
  , "import Syntax (Name(..), Assoc(..), OpFixity(..), Module)"
  , "fixities : Fixities"
  , "fixities = Map.union (Map.fromList " <> shown (Map.toList (env Map.\\ defaultFixities)) <> ") Fixity.defaultFixities"
  , "outcome : String -> String"
  , "outcome s = case parseModules s of"
  , "  Err _ -> \"no parse\""
  , "  Ok ms -> case go [] ms of"
  , "    Ok trees -> \"tree \" <> show trees"
  , "    Err (FixityError place message) -> \"error \" <> show place <> \" \" <> message"
  , "go : [Module] -> [Module] -> Result FixityError [Module]"
  , "go found [] = Ok (reverse found)"
  , "go found (m :: ms) = case Fixity.resolveFixities fixities m of"
  , "  Ok tree -> go (tree :: found) ms"
  , "  Err e -> Err e" ]
  "outcome"

expected :: FixityEnv -> Text -> Text
expected env src = case parseFlatModules "t" src of
  Left _   -> "no parse"
  Right ms -> case traverse (resolveModule env) (toList ms) of
    Right trees                -> "tree " <> shown trees
    Left (FixityError s message) -> "error " <> shown s <> " " <> message

-- | The fixities of the built-in operators and of those that the prelude declares.
preludeFixities :: IO FixityEnv
preludeFixities = do
  src <- readFile "prelude/Prelude.prim"
  pure $ case parseFlatModules "t" src of
    Left _   -> Map.empty
    Right ms -> Map.fromList [ (n, f) | m <- toList ms, DFixity _ f ns <- moduleDecls m, n <- ns ] <> defaultFixities

prop_selfHostedFixity :: Property
prop_selfHostedFixity = withMaxSuccess 3 . forAll (vectorOf 300 genSource) $ \sources -> ioProperty $ do
  env   <- Map.insert (Qualified "S" "<+>") (OpFixity AssocRight 6) <$> preludeFixities
  found <- arranged env sources
  pure $ case found of
    Left e   -> counterexample (cs e) (property False)
    Right fs ->
      let wanted = map (expected env) sources
      in tabulate "outcomes" [ T.unpack (T.takeWhile (/= ' ') w) | w <- wanted ] . conjoin $
        counterexample "wrong number of results" (length fs == length sources) :
        [ counterexample (cs (s <> "\n" <> difference f w)) (f == w) | (s, f, w) <- L.zip3 sources fs wanted ]

-- | A small module with operator sequences. Many break a rule of the fixities, but all can be parsed.
genSource :: Gen Text
genSource = do
  top  <- fixityLines
  body <- frequency
    [ (4, ("x = " <>) <$> expr 3)
    , (1, (\p e -> "f (" <> p <> ") = " <> e) <$> pat 2 <*> expr 2)
    , (1, (\o e -> "a " <> o <> " b = a\ny = " <> e) <$> varOp <*> expr 2)
    , (1, (\e f w -> "x\n  | " <> e <> " = " <> f <> "\n  where\n    z = 1\n" <> T.unlines (map ("    " <>) w)) <$> expr 1 <*> expr 2 <*> fixityLines)
    , (1, (\e w f -> "x = do\n  y <- " <> e <> "\n  let\n    z = 1\n" <> T.unlines (map ("    " <>) w) <> "  " <> f) <$> expr 1 <*> fixityLines <*> expr 2)
    ]
  pure (T.unlines (top <> [body]))
  where
    fixityLines = choose (0, 2 :: Int) >>= \n -> vectorOf n $ do
      word <- elements ["infixl", "infixr", "infix"]
      p    <- choose (0, 9 :: Int)
      o    <- oneof [varOp, conOp]
      pure (word <> " " <> show p <> " " <> o)

    varOp = elements ["+", "-", "*", "<>", "==", "&&", "||", "$", ".", "<+>", "++", "`div`", "`f`", ">>="]
    conOp = elements ["::", ":+", ":|", "`Con`"]
    anyOp = frequency [(8, varOp), (3, conOp), (1, pure "S.<+>"), (1, pure "`S.f`")]

    -- Short ones are often right, long ones rarely.
    sequenceOf operator item = do
      n    <- frequency [(3, choose (0, 2)), (2, choose (3, 6 :: Int))]
      x    <- item
      rest <- vectorOf n ((\o y -> " " <> o <> " " <> y) <$> operator <*> item)
      pure (T.concat (x : rest))

    expr :: Int -> Gen Text
    expr n = sequenceOf anyOp $ frequency [(6, operand n), (1, ("-" <>) <$> operand n)]

    operand n
      | n <= 0    = elements ["a", "b", "1", "f x", "Con"]
      | otherwise = frequency
          [ (8, operand 0)
          , (1, (\e -> "(" <> e <> ")") <$> expr (n - 1))
          , (1, (\e f -> "[" <> e <> ", " <> f <> "]") <$> expr (n - 1) <*> expr (n - 1))
          , (1, (\e -> "g m.a { b = " <> e <> " }") <$> expr (n - 1))
          , (1, (\p e -> "(\\(" <> p <> ") -> " <> e <> ")") <$> pat (n - 1) <*> expr (n - 1))
          , (1, (\e f g -> "(if " <> e <> " then " <> f <> " else " <> g <> ")") <$> expr (n - 1) <*> expr (n - 1) <*> expr (n - 1))
          , (1, (\o e -> "(let infixr 6 " <> o <> " in " <> e <> ")") <$> varOp <*> expr (n - 1))
          , (1, (\p e -> "(case a of " <> p <> " -> " <> e <> ")") <$> pat (n - 1) <*> expr (n - 1))
          ]

    pat :: Int -> Gen Text
    pat n = sequenceOf conOp $ if n <= 0 then elements ["a", "_", "1", "Con b"] else frequency
      [ (4, pat 0 >>= \p -> pure ("(" <> p <> ")")), (4, elements ["a", "_", "2"]), (1, (\p -> "w@(" <> p <> ")") <$> pat (n - 1))
      , (1, (\p -> "[" <> p <> "]") <$> pat (n - 1)), (1, (\p -> "R { q = " <> p <> " }") <$> pat (n - 1)) ]

spec_selfHostedFixity :: Spec
spec_selfHostedFixity = describe "fixities in the language itself" $ do
  it "make the same trees as the Haskell compiler of all of our sources" $ do
    env     <- preludeFixities
    sources <- allSources
    found   <- arranged env sources
    let wrong fs = [ difference f w | (f, w) <- zip fs (map (expected env) sources), f /= w || not ("tree " `T.isPrefixOf` f) ]
    map (\fs -> (length fs, wrong fs)) found `shouldBe` Right (length sources, [])

  it "are the same for what is built in" $ do
    found <- applied ["Lexer", "Syntax", "Fixity"] ["import Fixity (defaultFixities)", "import Map"] "\\_ -> show (Map.toList defaultFixities)" [""]
    found `shouldBe` Right [shown (Map.toList defaultFixities)]

  it "cope with long sequences in the stack of a browser" $ do
    let chain n o = "x = 1" <> T.replicate n (" " <> o <> " 1")
        sources = [chain 300 "+", chain 300 "<>", "f (" <> T.intercalate " :: " (replicate 300 "x") <> ") = 1"]
    env   <- preludeFixities
    found <- arranged env sources
    found `shouldBe` Right (map (expected env) sources)
