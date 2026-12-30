{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Running the parts of the compiler that are written in the language itself.
module Primordial.SelfHosted.Run
  ( allSources
  , applied
  , examplesIn
  , frontEnd
  , ourPrograms
  , ourRoots
  , preparedBase
  , quoted
  , usingAll
  ) where

import Primordial.Prelude

import System.Directory ( doesFileExist
                        , listDirectory
                        )
import System.FilePath  ( takeDirectory
                        , takeExtension
                        , (</>)
                        )

import qualified Data.Char as C
import qualified Data.List as L
import qualified Data.Text as T
import qualified Numeric   as N

import Primordial.Join       ( joinProgram )
import Primordial.Run        ( runMainInStack )
import Primordial.Syntax.AST ( compilerModules
                             , preludeModule
                             )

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
allSources = allFiles >>= traverse readFile

allFiles :: IO [FilePath]
allFiles = concat <$> for ["compiler", "examples", "prelude"] (\dir ->
  map (dir </>) . filter ((== ".prim") . takeExtension) <$> listDirectory dir)

-- | The same, each with the modules that it imports. A file is taken as it is if it imports one of prelude/ from there.
ourPrograms :: IO [Text]
ourPrograms = allFiles >>= traverse (\path -> do
  src <- readFile path
  let locate :: Text -> IO (Maybe (FilePath, Text))
      locate n = do
        let file = takeDirectory path </> cs n <> ".prim"
        exists <- doesFileExist file
        if exists then Just . (,) file <$> readFile file else pure Nothing
  either (const src) snd <$> joinProgram locate path src)

-- | Without those that are modules of another one, which has all of them in it, and without what comes with the compiler.
ourRoots :: IO [Text]
ourRoots = ourPrograms <&> \programs ->
  let modules = map headers programs
      elsewhere i n = or [ n `elem` ns | (j, ns) <- zip [0 :: Int ..] modules, j /= i ]
  in [ p | (i, p, ns) <- L.zip3 [0 ..] programs modules, not (maybe False (\n -> n `elem` compilerModules || elsewhere i n) (own p ns)) ]
  where
    headers p = [ T.takeWhile C.isAlphaNum n | l <- T.lines p, Just n <- [T.stripPrefix "module " l] ]
    -- The name of the first module, if the program has a header.
    own p ns = if any ("module " `T.isPrefixOf`) (take 1 (dropWhile (\l -> T.null l || "--" `T.isPrefixOf` l) (T.lines p))) then head ns else Nothing

-- | The programs in one of our own specs: its strings with several lines, and its lists of strings, whose elements are the
-- lines. What isn't a literal is left out, so some of them are no programs.
examplesIn :: FilePath -> IO [Text]
examplesIn path = ordNub . go . T.unpack <$> readFile path
  where
    go s = case s of
      [] -> []
      '[' : _ | [(ls@(_ : _), rest)] <- reads s -> T.unlines (map T.pack ls) : go rest
      -- The character for a quote isn't the beginning of a string.
      '\'' : '"' : '\'' : rest -> go rest
      '"' : _ | [(t, rest)] <- reads s -> [ T.pack t | '\n' `elem` t ] <> go rest
      _ : rest -> go rest

-- * Loading programs

-- | The modules that @Load@ needs, and itself.
frontEnd :: [Text]
frontEnd = ["Lexer", "Syntax", "Parser", "Fixity", "Builtins", "Errors", "Deps", "Resolve", "Scope", "Load"]

-- | An expression for what comes with the compiler: a @Result Problem Base@, given to @Load.load@.
preparedBase :: IO Text
preparedBase = do
  sources <- for compilerModules $ \n -> (,) n <$> readFile (cs ("prelude/" <> n <> ".prim"))
  let source n = quoted (fromMaybe "" (L.lookup n sources))
  pure $ "Load.prepare " <> source preludeModule <> " ["
    <> T.intercalate ", " [ "(" <> quoted n <> ", " <> source n <> ")" | n <- compilerModules, n /= preludeModule ] <> "]"

-- | A program that needs all that comes with the compiler.
usingAll :: Text
usingAll = T.unlines ([ "import " <> n | n <- compilerModules ] <> [ "main = 1" ])
