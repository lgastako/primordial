{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Comparing what the compiler in the language itself makes of programs with what the Haskell compiler makes of them.
module Primordial.SelfHosted.Compared
  ( agree
  , agreeing
  , codeGenerator
  , inParts
  , judged
  , resolvedAlone
  , typeChecker
  , versions
  ) where

import Primordial.Prelude

import Test.Hspec      ( Expectation
                       , shouldBe
                       )
import Test.QuickCheck ( Property
                       , conjoin
                       , counterexample
                       , ioProperty
                       , property
                       , tabulate
                       )

import qualified Data.List as L
import qualified Data.Text as T

import Primordial.Compile          ( parseOld )
import Primordial.SelfHosted.Run   ( frontEnd )
import Primordial.SelfHosted.Shown ( difference )
import Primordial.Syntax           ( fixProgram
                                   , parseFlat
                                   )
import Primordial.Syntax.AST       ( Module )
import Primordial.Syntax.Resolve   ( InScope( inFixities )
                                   , builtinExports
                                   , openly
                                   , resolveNames
                                   , scopeOf
                                   )
import Primordial.Syntax.Scope     ( checkModule )
import Primordial.Typecheck        ( Old )

-- | The modules of the compiler up to the one that checks a whole program.
typeChecker :: [Text]
typeChecker = frontEnd <> ["Helpers", "Types", "Kinds", "Elaborate", "Deriving", "Unify", "Infer", "Classes", "Typecheck", "Parts", "Exhaustive", "NewConstructors", "Check"]

-- | And those that code is generated with.
codeGenerator :: [Text]
codeGenerator = typeChecker <> ["Steps", "Core", "Desugar", "Strictness", "Encode", "Runtime", "Generate"]

-- | Does this for several parts of the sources at the same time.
inParts :: ([Text] -> IO (Either Text [Text])) -> [Text] -> IO (Either Text [Text])
inParts run sources = do
  found <- traverse wait =<< traverse (async . run) (filter (not . null) parts)
  -- Taking the first of each part, then the second, and so on, is the order of the sources.
  pure (concat . L.transpose <$> sequenceA found)
  where
    count = 4 :: Int
    parts = [ [ x | (k, x) <- zip [0 ..] sources, k `mod` count == i ] | i <- [0 .. count - 1] ]

-- | A module that can only use what is built in, with its names resolved, or why there is none.
resolvedAlone :: Text -> Either Text Module
resolvedAlone source = do
  flat  <- first (const "no parse") (parseFlat "t" (fst (versions source)))
  fixed <- first (const "no parse") (fixProgram (inFixities scope) flat)
  case resolveNames scope fixed of
    (errs, m) | null errs, null (checkModule (scopeOf scope) m) -> Right m
    _                                                          -> Left "not in scope"
  where
    scope = openly builtinExports

-- | A source can have an older version of itself after it.
versions :: Text -> (Text, Maybe Old)
versions source = case T.splitOn "\1" source of
  s : old : _ -> (s, rightToMaybe (parseOld "old" old))
  _           -> (source, Nothing)

-- | Whether all results are what they should be, with the kinds of results and errors.
agreeing :: IO (Either Text [Text]) -> [Text] -> [Text] -> Property
agreeing run programs wanted = ioProperty $ run <&> \case
  Left e   -> counterexample (cs e) (property False)
  Right fs -> tabulate "outcomes" (map (T.unpack . T.take 12 . T.takeWhile (`notElem` (" :" :: [Char]))) wanted) . tabulate "errors" (concatMap messages wanted) . conjoin $
    counterexample "wrong number of results" (length fs == length programs) :
    [ counterexample (cs (s <> "\n" <> difference f w)) (f == w) | (s, f, w) <- L.zip3 programs fs wanted ]
  where
    -- The first words of each, without the names.
    messages w = ordNub [ T.unpack (T.unwords (take 7 (filter (T.all (/= '\'')) (T.words (T.takeWhile (`notElem` ("\"\\" :: [Char])) m))))) | m <- drop 1 (T.splitOn "), \"" w), not ("right" `T.isPrefixOf` w) ]

-- | Sources with what the Haskell compiler makes of them.
judged :: (Text -> Text) -> [Text] -> [(Text, Text)]
judged expected sources = [ (s, expected s) | s <- sources ]

agree :: ([Text] -> IO (Either Text [Text])) -> [(Text, Text)] -> Expectation
agree run programs = do
  found <- run (map fst programs)
  map disagreements found `shouldBe` Right []
  where
    disagreements fs =
      [ "wrong number of results" | length fs /= length programs ] <>
      [ s <> "\n" <> difference f w | ((s, w), f) <- zip programs fs, f /= w ]
