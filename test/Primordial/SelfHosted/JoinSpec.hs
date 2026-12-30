{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections     #-}

-- | Joining the files of a program, in the compiler in the language itself (@compiler/Join.prim@), compared with "Primordial.Join".
module Primordial.SelfHosted.JoinSpec
  ( prop_selfHostedJoin
  , spec_selfHostedJoin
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
                       , elements
                       , forAll
                       , frequency
                       , sublistOf
                       , vectorOf
                       , withMaxSuccess
                       )

import qualified Data.List as L
import qualified Data.Text as T

import Primordial.Join                ( joinProgram )
import Primordial.SelfHosted.Compared ( agree
                                      , agreeing
                                      , codeGenerator
                                      , judged
                                      )
import Primordial.SelfHosted.Run      ( applied )
import Primordial.Syntax.AST          ( Pos(..)
                                      , Span(..)
                                      )
import Primordial.Syntax.Files        ( renderError )

-- | The text of a program's own file, and other files by the names of modules. Files are looked for in d.
type Files' = (Text, [(Text, Text)])

written :: Files' -> Text
written (own, others) = T.intercalate "\1" (own : concat [ [n, text] | (n, text) <- others ])

-- | The joined text, and where each of its lines comes from; or what is wrong. After a @!@ comes each module that was looked for.
joined :: [Text] -> IO (Either Text [Text])
joined = applied (codeGenerator <> ["Files", "Compile", "Join"])
  [ "import Files", "import Join", "import Lexer", "import Syntax"
  , "outcome : String -> String"
  , "outcome text = case map pack (splitOn '\\u{1}' (unpack text)) of"
  , "  own :: others -> go others \"\" (Join.joinProgram \"d/p.prim\" own)"
  , "  _ -> \"\""
  , "go others asked search = case search of"
  , "  Join.NotJoined e -> asked <> e"
  , "  Join.Look n found -> go others (asked <> \"!\" <> n) (found (file n others))"
  , "  Join.Found j -> asked <> j.text <> concatStrings (map (\\l -> Files.renderError j.files (Syntax.Span (Lexer.Place l 1) (Lexer.Place l 1)) \"\") (upTo 1 (length (splitLines j.text))))"
  , "file n others = case others of"
  , "  m :: text :: rest -> if m == n then Just (\"d/\" <> n <> \".prim\", text) else file n rest"
  , "  _ -> Nothing"
  , "upTo : Int -> Int -> [Int]"
  , "upTo a b = if a > b then [] else a :: upTo (a + 1) b" ]
  "outcome"

expected :: Text -> Text
expected text = T.strip (asked <> either identity shown result)
  where
    (own, others) = case T.splitOn "\1" text of
      o : rest -> (o, pairs rest)
      []       -> ("", [])
    pairs = \case
      n : t : rest -> (n, t) : pairs rest
      _            -> []
    locate :: Text -> State Text (Maybe (FilePath, Text))
    locate n = (("d/" <> cs n <> ".prim",) <$> L.lookup n others) <$ modify (<> ("!" <> n))
    (result, asked) = runState (joinProgram locate "d/p.prim" own) ""
    shown (files, t) = t <> T.concat [ renderError files (Span (Pos l 1) (Pos l 1)) "" | l <- [1 .. length (T.splitOn "\n" t)] ]

spec_selfHostedJoin :: Spec
spec_selfHostedJoin = describe "joining files in the language itself" $ do
  it "gives the same text, lines and errors" $
    agree joined (judged expected (map written programs))
  it "names the file that can't be read" $ do
    found <- joined (map written [ ("import A\nx = = 1", []), ("import A\n", [("A", "module A () where\nx = (")]) ])
    map (map (T.intercalate ":" . take 2 . T.splitOn ":")) found `shouldBe` Right [ "d/p.prim:2", "!Ad/A.prim:2" ]
  where
    a = ("A", "module A (y) where\ny = 1\n")
    programs =
      [ ("", []), ("x = 1", []), ("import A\n", []), ("import A", [a]), ("import A\n\n", [a]), ("import A\n-- end", [a])
      , ("import A\nmodule A (y) where\ny = 2\n", [a]), ("module A (y) where\nimport A\ny = 1\n", [a])
        -- What isn't the file of the module
      , ("import A", [("A", "")]), ("import A", [("A", "y = 1\n")]), ("import A", [("A", "module B (y) where\ny = 1\n")])
      , ("import A", [("A", snd a <> "module B () where\n")]), ("import Main", [("Main", "x = 1")])
        -- What comes with the compiler
      , ("import Map\nimport A", [a]), ("import A\nimport Map\nimport List", [a, ("List", "x"), ("Map", "x")]), ("import A", [("A", "module A () where\nimport Set\n"), ("Set", "")])
      , ("import Prelude hiding (map)\nimport A as B\nimport A", [a])
        -- Imports of imports
      , ("import B", [a, ("B", "module B () where\nimport A"), ("C", "nonsense")]), ("import B\nimport A", [("A", "module A () where\nimport B"), ("B", "module B () where\nimport A\n")])
      , ("module P () where\nimport A\nmodule Q () where\nimport B\nimport A", [a, ("B", "module B () where\nimport Q\nimport P")])
        -- Lines and characters
      , ("-- \28450\n\timport A", []), ("import A -- \28450", [("A", "module A () where\n-- \128512\r\n\n")]) ]

prop_selfHostedJoin :: Property
prop_selfHostedJoin = withMaxSuccess 1 . forAll (map (map written) (vectorOf 100 genFiles)) $ \programs ->
  agreeing (joined programs) programs (map expected programs)

-- | Files that import each other. Some are missing, and a few aren't what they should be.
genFiles :: Gen Files'
genFiles = do
  own    <- body "x"
  header <- elements ["", "", "module P (x) where\n"]
  there  <- sublistOf modules
  others <- for there $ \n -> do
    called <- frequency [(20, pure n), (1, elements modules)]
    (n,) . (("module " <> called <> " (y) where\n") <>) <$> body "y"
  more   <- frequency [(4, pure ""), (1, ("module D (y) where\n" <>) <$> body "y")]
  pure (header <> own <> (if T.null more then "" else "\n" <> more), others)
  where
    modules = ["A", "B", "C", "D", "E"]
    body v = do
      k       <- choose (0, 3 :: Int)
      imports <- vectorOf k (frequency [(12, elements modules), (1, elements ["Map", "List"])])
      end     <- elements ["", "\n", "\n\n", "\n-- end"]
      pure (T.concat [ "import " <> n <> "\n" | n <- imports ] <> v <> " = 1" <> end)
