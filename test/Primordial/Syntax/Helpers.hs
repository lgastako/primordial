{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Parsing small sources in tests, with the compiler in the language itself and nothing but what is built in.
module Primordial.Syntax.Helpers
  ( exprAs
  , failsWith
  , moduleAs
  , patAs
  , treeAs
  ) where

import Primordial.Prelude

import qualified Data.Text as T

import Primordial.Own ( Prelude'( None )
                      , syntaxWith
                      , treeWith
                      )

-- | An expression or a pattern printed back, with all parentheses; or the errors. Both are put into a definition.
exprAs, patAs :: Text -> Either Text Text
exprAs src = within "it = " <$> moduleAs ("it =\n" <> indented 2 src <> "\n")
patAs src  = T.dropEnd 5 . within "       " . T.drop 1 . T.dropWhile (/= '\n') <$> moduleAs ("it = \\case\n" <> indented 2 (src <> " -> 1") <> "\n")

indented :: Int -> Text -> Text
indented k = T.intercalate "\n" . map (T.replicate k " " <>) . T.splitOn "\n"

-- | What comes after this, without the indentation that it gives the other lines.
within :: Text -> Text -> Text
within before = T.intercalate "\n" . map (T.drop (T.length before)) . T.lines

-- | The modules of a source, printed back.
moduleAs :: Text -> Either Text Text
moduleAs = syntaxWith None "t"

-- | Its syntax tree, without the places.
treeAs :: Text -> Either Text Text
treeAs = map (withoutSpans . T.strip) . treeWith None "t"
  where
    -- Most are the argument of a constructor, and some are in a tuple with a name.
    withoutSpans = T.replace "(#, " "(" . T.replace " (#)" "" . T.concat . pieces
    pieces t = case T.breakOn "Span (Place " t of
      (a, b) | T.null b  -> [a]
             | otherwise -> a : "#" : pieces (T.drop 1 (T.dropWhile (/= ')') (T.drop 1 (T.dropWhile (/= ')') b))))

failsWith :: Text -> Either Text a -> Bool
failsWith why = either (T.isInfixOf why) (const False)
