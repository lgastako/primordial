{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}

-- | The JavaScript host that runs compiled programs, embedded in the
-- executable so that @primordial run@ works from anywhere.
module Primordial.Host
  ( nodeCommand
  , withHostDir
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

-- | The command that runs a script under Node with a large stack.
--
-- Recursion that isn't in tail position uses the WASM stack, and so does
-- forcing nested thunks; Node's default of about 1 MB overflows after some ten
-- thousand calls. V8's limit has to stay below the real one, so a shell raises
-- that first, to 256 MB or as far as the system allows (macOS stops at 64 MB).
nodeCommand :: [[Char]] -> (FilePath, [[Char]])
nodeCommand args = ("sh", ["-c", script, "node"] <> args)
  where
    script = "for kb in 262144 65520; do "
          <> "ulimit -s $kb 2>/dev/null && exec node --stack-size=$((kb - 4096)) \"$@\"; "
          <> "done; exec node \"$@\""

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
