{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}

-- | The compiler that is written in the language itself (@compiler/@), embedded in the
-- executable. The host runs it in a thread of its own (@host/compiling.mjs@).
module Primordial.SelfHosted
  ( compilerModule
  , writeCompiler
  ) where

import Primordial.Prelude

import Data.FileEmbed   ( embedDir )
import System.Directory ( createDirectoryIfMissing )
import System.FilePath  ( (</>) )

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Text       as T

import Primordial.Compile ( compileModule
                          , providedSources
                          )
import Primordial.Join    ( joinProgram )

compilerFiles :: Map FilePath ByteString
compilerFiles = Map.fromList $(embedDir "compiler")

-- | The compiler as this one compiles it. Its @main@ is a function that the host applies.
compilerModule :: Either Text ByteString
compilerModule = do
  start       <- note "Endpoint.prim is missing" (source "Endpoint")
  (files, src) <- runIdentity (joinProgram (pure . located) (fileOf "Endpoint") start)
  compileModule files src
  where
    located n = (,) (fileOf n) <$> source n
    source n  = decodeUtf8 <$> Map.lookup (fileOf n) compilerFiles

    fileOf :: Text -> FilePath
    fileOf n = cs n <> ".prim"

-- | Write what the host needs to run it into a directory: the module, the sources of the
-- modules that come with the compiler, and their names in order, the prelude first.
writeCompiler :: FilePath -> IO (Either Text ())
writeCompiler dir = for compilerModule $ \bytes -> do
  createDirectoryIfMissing True dir
  BS.writeFile (dir </> "compiler.wasm") bytes
  for_ providedSources $ \(n, src) -> BS.writeFile (dir </> (cs n <> ".prim")) (encodeUtf8 src)
  BS.writeFile (dir </> "names") (encodeUtf8 (T.unlines (map fst providedSources)))
