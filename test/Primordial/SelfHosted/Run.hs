{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Running the parts of the compiler that are written in the language itself.
module Primordial.SelfHosted.Run
  ( allSources
  , applied
  , quoted
  ) where

import Primordial.Prelude

import System.Directory ( listDirectory )
import System.FilePath  ( takeExtension
                        , (</>)
                        )

import qualified Data.Char as C
import qualified Data.Text as T
import qualified Numeric   as N

import Primordial.Run ( runMainInStack )

-- | What a function from strings to strings, written with these modules of the compiler, makes of
-- each source. The stack is as small as in a browser.
applied :: [Text] -> [Text] -> Text -> [Text] -> IO (Either Text [Text])
applied names imports function sources = do
  modules <- for names $ \n -> readFile ("compiler" </> cs n <> ".prim")
  let program = T.unlines $ imports <>
        [ "main : String"
        , "main = intercalate \"\\n;\\n\" (map (" <> function <> ") sources)"
        , "sources : [String]"
        , "sources = [" <> T.intercalate ", " (map quoted sources) <> "]" ] <> modules
  shown <- runMainInStack 1 program
  pure $ do
    -- It is shown as a literal of JavaScript, which is one of Haskell if there are no control
    -- characters in it.
    text <- note "not a string" . readMaybe . T.unpack =<< shown
    pure (map T.strip (T.splitOn "\n;\n" (T.pack text <> "\n")))

-- | A string literal, with nothing in it but ASCII.
quoted :: Text -> Text
quoted s = "\"" <> T.concatMap escaped s <> "\""
  where
    escaped c
      | c == '"' || c == '\\'              = T.pack ['\\', c]
      | C.isAscii c && not (C.isControl c) = T.singleton c
      | otherwise                          = "\\u{" <> cs (N.showHex (C.ord c) "") <> "}"

-- | All files in the language that we have.
allSources :: IO [Text]
allSources = do
  files <- concat <$> for ["compiler", "examples", "prelude"] (\dir ->
    map (dir </>) . filter ((== ".prim") . takeExtension) <$> listDirectory dir)
  traverse readFile files
