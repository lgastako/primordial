{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Joining the files of a program into one text.
--
-- That text is the program as far as everything else is concerned: it is what
-- gets compiled, what the program can read as its own source, what a person
-- approves changes of and what versions are named by. It compiles by itself,
-- because a module that is in the text is never looked for in a file. A program
-- that is a single file is that file, unchanged.
--
-- The program's own file comes first, so its lines keep their numbers, and then
-- the modules by name, so that the order doesn't depend on who imports what.
module Primordial.Join
  ( joinProgram
  ) where

import Primordial.Prelude

import Data.List ( partition )

import qualified Data.Map.Strict as Map
import qualified Data.Text       as T

import Primordial.Syntax       ( parseFlatModules
                               , renderSyntaxError
                               )
import Primordial.Syntax.AST
import Primordial.Syntax.Files ( Files
                               , filesFrom
                               , oneFile
                               , renderError
                               )

-- | Find the modules that a program imports, given a way to get the file of a
-- module: its path and its text. A module without a file is left for the compiler to
-- report, but one that isn't what it should be is an error, already rendered. So is
-- a file for a module that comes with the compiler: it would never be used.
joinProgram :: Monad m => (Text -> m (Maybe (FilePath, Text))) -> FilePath -> Text -> m (Either Text (Files, Text))
joinProgram locate file src = runExceptT $ do
  own <- toList <$> orThrow (parsed file src)
  let start = Map.fromList [ (nameOfModule m, Nothing) | m <- own ]
  found <- concatMapM (importedBy file) own >>= collect start
  pure (join' [ (path, text) | Just (path, text) <- Map.elems found ])
  where
    orThrow = either throwError pure

    -- The modules that a module in a file imports and that have to be found.
    importedBy path m = do
      let (provided, others) = partition (\(Import _ n _ _) -> n `elem` compilerModules) (moduleImports m)
      for_ provided $ \(Import s n _ _) -> lift (locate n) >>= \case
        Nothing         -> pass
        Just (unused, _) -> throwError . renderError (oneFile path) s $
          "the module '" <> n <> "' comes with the compiler, so the file " <> cs unused <> " would not be used; give that module another name"
      pure [ n | Import _ n _ _ <- others ]

    -- What is known of each module: nothing more to do, or its file.
    collect seen = \case
      [] -> pure seen
      n : rest
        | Map.member n seen -> collect seen rest
        | otherwise         -> lift (locate n) >>= \case
            Nothing           -> collect (Map.insert n Nothing seen) rest
            Just (path, text) -> do
              m <- orThrow (parsed path text >>= only path n)
              more <- importedBy path m
              collect (Map.insert n (Just (path, text)) seen) (more <> rest)

    join' = \case
      []      -> (oneFile file, src)
      modules -> (filesFrom file (reverse starts), text)
        where
          (starts, text) = foldl' append ([], src) modules
    append (starts, text) (path, more) = ((1 + T.count "\n" before, path) : starts, before <> more)
      where
        before = text <> (if T.null text || "\n" `T.isSuffixOf` text then "\n" else "\n\n")

parsed :: FilePath -> Text -> Either Text (NonEmpty Module)
parsed path = first (renderSyntaxError (oneFile path)) . parseFlatModules path

-- | The file of a module has that module in it, under its own name.
only :: FilePath -> Text -> NonEmpty Module -> Either Text Module
only path n = \case
  m :| [] | isJust (moduleHeader m), nameOfModule m == n -> Right m
  _ -> Left . renderError (oneFile path) (Span (Pos 1 1) (Pos 1 1)) $
    "this file has to hold the module '" <> n <> "' and nothing else, so it has to begin with: module " <> n <> " (...) where"
