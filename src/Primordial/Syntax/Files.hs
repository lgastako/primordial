{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Which file each line of a program comes from, for error messages.
--
-- A program that is spread over several files is compiled as one text, which
-- "Primordial.Join" makes, and every position in a syntax tree is one in that
-- text. Only showing a position turns it into one in a file.
module Primordial.Syntax.Files
  ( Files
  , filesFrom
  , oneFile
  , renderError
  , rootFile
  , showLine
  ) where

import Primordial.Prelude hiding ( IsString )

import Data.String ( IsString( fromString ) )

import qualified Data.Map.Strict as Map

import Primordial.Syntax.AST ( Pos( Pos )
                             , Span( Span )
                             )

-- | The file a text begins with, and the later ones by their first lines.
data Files = Files FilePath (Map Int FilePath)
  deriving (Eq, Show)

-- | So that a literal can be the name of the only file.
instance IsString Files where
  fromString = oneFile

oneFile :: FilePath -> Files
oneFile file = Files file Map.empty

-- | The first file, and where in the text the others start.
filesFrom :: FilePath -> [(Int, FilePath)] -> Files
filesFrom file = Files file . Map.fromList

rootFile :: Files -> FilePath
rootFile (Files file _) = file

-- | The file that a line of the text comes from, and its number there.
locate :: Files -> Int -> (FilePath, Int)
locate (Files file later) line = case Map.lookupLE line later of
  Just (start, other) -> (other, line - start + 1)
  Nothing             -> (file, line)

-- | A position as @line:column@, in its file.
showLine :: Files -> Pos -> Text
showLine files (Pos line col) = show (snd (locate files line)) <> ":" <> show col

-- | One error, like those of other compilers: @file:line:col: error:@.
renderError :: Files -> Span -> Text -> Text
renderError files (Span start@(Pos line _) _) msg =
  cs (fst (locate files line)) <> ":" <> showLine files start <> ": error:\n  " <> msg <> "\n"
