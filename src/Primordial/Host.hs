{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}

-- | The JavaScript host that runs compiled programs, embedded in the
-- executable so that @primordial run@ works from anywhere.
module Primordial.Host
  ( withHostDir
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
withHostDir act = do
  tmp  <- getTemporaryDirectory
  uuid <- UUID.nextRandom
  let dir = tmp </> ("primordial-host-" <> UUID.toString uuid)
  for_ hostFiles $ \(path, bytes) -> do
    createDirectoryIfMissing True (takeDirectory (dir </> path))
    BS.writeFile (dir </> path) bytes
  act dir `finally` removeDirectoryRecursive dir
