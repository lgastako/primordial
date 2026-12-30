{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}

-- | The compiler that is written in the language itself (@compiler/@), compiled when this library is
-- built. The host runs it in a thread of its own (@host/compiling.mjs@).
module Primordial.SelfHosted
  ( Outcome(..)
  , Wanted(..)
  , compileFiles
  , writeCompiler
  ) where

import Primordial.Prelude

import Data.FileEmbed   ( bsToExp )
import System.Directory ( createDirectoryIfMissing
                        , doesFileExist
                        )
import System.FilePath  ( (</>) )
import System.Process   ( readProcessWithExitCode )

import qualified Data.ByteString as BS
import qualified Data.Text       as T

import Primordial.Compile            ( providedSources )
import Primordial.Host               ( withHostDir
                                     , withTemporaryDir
                                     )
import Primordial.SelfHosted.Source  ( compilerModule )

compiled :: ByteString
compiled = $(either (panic . ("the compiler in compiler/ has errors:\n" <>)) bsToExp compilerModule)

-- | Write what the host needs to run it into a directory: the module, the sources of the
-- modules that come with the compiler, and their names in order, the prelude first.
writeCompiler :: FilePath -> IO ()
writeCompiler dir = do
  createDirectoryIfMissing True dir
  BS.writeFile (dir </> "compiler.wasm") compiled
  for_ providedSources $ \(n, src) -> BS.writeFile (dir </> (cs n <> ".prim")) (encodeUtf8 src)
  BS.writeFile (dir </> "names") (encodeUtf8 (T.unlines (map fst providedSources)))

-- | What to make of a program: a module for the host to run, a module with any @main@, or only
-- the types of its definitions.
data Wanted = AProgram | AnyModule | Types
  deriving (Eq, Show)

data Outcome
  = Made ByteString Text  -- ^ the module, and the text of all files that it was made from
  | Typed [Text]
  | Rejected Text         -- ^ the errors in the program
  | Broken Text           -- ^ why the compiler could not do its work
  deriving (Eq)

-- | What it makes of a program, given the program's own file and perhaps that of the version before it. Also
-- gives what there is to say about that.
compileFiles :: Wanted -> FilePath -> Maybe FilePath -> IO (Outcome, Text)
compileFiles wanted file since = withHostDir $ \host -> withTemporaryDir "primordial-compile" $ \dir -> do
  let (out, source) = (dir </> "out.wasm", dir </> "out.prim")
      args = [host </> "compile.mjs", dir </> "compiler", name, file]
        <> foldMap (\old -> ["--since", old]) since
        <> (if wanted == Types then [] else ["--out", out, "--source", source])
  writeCompiler (dir </> "compiler")
  result <- try (readProcessWithExitCode "node" args "")
  case result of
    Left e -> pure (Broken ("could not start node: " <> show (e :: IOException)), "")
    Right (ExitFailure 1, _, err) -> pure (Rejected (T.strip (cs err)), "")
    Right (ExitFailure _, _, err) -> pure (Broken (T.strip (cs err)), "")
    Right (ExitSuccess, types, said)
      | wanted == Types -> pure (Typed (lines (cs types)), T.strip (cs said))
      | otherwise       -> do
          written <- doesFileExist source
          if written
            then (\bytes text -> (Made bytes (decodeUtf8 text), T.strip (cs said))) <$> BS.readFile out <*> BS.readFile source
            else pure (Broken "it wrote nothing", "")
  where
    name = case wanted of
      AProgram  -> "program"
      AnyModule -> "module"
      Types     -> "types"
