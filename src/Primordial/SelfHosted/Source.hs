{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}

-- | The source of the compiler that is written in the language itself (@compiler/@), and what
-- this one makes of it.
module Primordial.SelfHosted.Source
  ( compilerModule
  ) where

import Primordial.Prelude

import Data.FileEmbed ( embedDir )

import qualified Data.Map.Strict as Map

import Primordial.Compile ( compileModule )
import Primordial.Join    ( joinProgram )

compilerFiles :: Map FilePath ByteString
compilerFiles = Map.fromList $(embedDir "compiler")

-- | The compiler as a module. Its @main@ is a function that the host applies.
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
