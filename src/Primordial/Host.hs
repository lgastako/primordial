{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}

-- | The JavaScript host that runs compiled programs, embedded in the
-- executable so that @primordial run@ works from anywhere.
module Primordial.Host
  ( withHostDir
  , withTemporaryDir
  ) where

import Primordial.Prelude

import Data.FileEmbed   ( embedDir )
import System.Directory ( createDirectoryIfMissing
                        , getTemporaryDirectory
                        , removeDirectoryRecursive
                        )
import System.FilePath  ( takeDirectory
                        , (</>)
                        )

import qualified Data.ByteString as BS
import qualified Data.UUID       as UUID
import qualified Data.UUID.V4    as UUID

hostFiles :: [(FilePath, ByteString)]
hostFiles = $(embedDir "host")

-- | Unpack the host into a fresh temporary directory, run the action with
-- the directory's path, and remove the directory afterwards.
withHostDir :: (FilePath -> IO a) -> IO a
withHostDir act = withTemporaryDir "primordial-host" $ \dir -> do
  for_ hostFiles $ \(path, bytes) -> do
    createDirectoryIfMissing True (takeDirectory (dir </> path))
    BS.writeFile (dir </> path) bytes
  act dir

-- | A new temporary directory, whose name begins like this, for as long as the action runs.
withTemporaryDir :: [Char] -> (FilePath -> IO a) -> IO a
withTemporaryDir prefix act = do
  tmp  <- getTemporaryDirectory
  uuid <- UUID.nextRandom
  let dir = tmp </> (prefix <> "-" <> UUID.toString uuid)
  createDirectoryIfMissing True dir
  act dir `finally` removeDirectoryRecursive dir
