{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedLabels  #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Programs in a web page, served by @primordial serve@, in Chromium (or
-- Chrome) and in Firefox. A browser that isn't installed is reported as pending.
module Primordial.BrowserSpec
  ( test_browser
  ) where

import Primordial.Prelude

import Control.Lens       ( (^.) )
import System.Directory   ( doesFileExist
                          , findExecutable
                          )
import System.Environment ( getExecutablePath
                          , setEnv
                          )
import System.FilePath    ( takeDirectory
                          , (</>)
                          )
import Test.Hspec         ( Spec
                          , it
                          , pendingWith
                          , shouldBe
                          )
import Test.Tasty         ( TestTree
                          , localOption
                          )
import Test.Tasty.Hspec   ( TreatPendingAs( TreatPendingAsSuccess )
                          , testSpec
                          )

import Primordial.Run ( runNode )

-- | A pending test counts as a failure unless this says otherwise.
test_browser :: IO TestTree
test_browser = do
  build <- takeDirectory . takeDirectory <$> getExecutablePath
  setEnv "PRIMORDIAL" (build </> "primordial" </> "primordial")
  browsers <- traverse found [chromium, firefox]
  localOption TreatPendingAsSuccess <$> testSpec "programs in a web page" (traverse_ spec browsers)

-- | A browser, and where it is if it is installed.
spec :: (Browser, Maybe FilePath) -> Spec
spec (browser, path) =
  it (cs ("run, change themselves and can be stopped in " <> browser ^. #name <> " (" <> cs checks <> ")")) $
    if isNothing path
      then pendingWith (cs ("SKIPPED: " <> browser ^. #name <> " isn't installed, so nothing was tested in it"))
      else do
        r <- runNode "--test" [checks]
        void r `shouldBe` Right ()
  where
    checks :: FilePath
    checks = "host/test/browser" </> browser ^. #script

data Browser = Browser
  { name     :: Text
  , script   :: FilePath
  , variable :: [Char]      -- ^ Tells the script where the browser is.
  , commands :: [FilePath]
  , apps     :: [FilePath]  -- ^ Where it is on a Mac.
  }
  deriving (Generic)

chromium :: Browser
chromium = Browser
  { name     = "Chromium"
  , script   = "check-chromium.mjs"
  , variable = "CHROMIUM"
  , commands = ["chromium", "chromium-browser", "google-chrome", "google-chrome-stable"]
  , apps     =
      [ "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
      , "/Applications/Chromium.app/Contents/MacOS/Chromium"
      ]
  }

firefox :: Browser
firefox = Browser
  { name     = "Firefox"
  , script   = "check-firefox.mjs"
  , variable = "FIREFOX"
  , commands = ["firefox", "firefox-esr"]
  , apps     = ["/Applications/Firefox.app/Contents/MacOS/firefox"]
  }

-- | Look for a browser, and tell its script where it is.
found :: Browser -> IO (Browser, Maybe FilePath)
found browser = do
  onPath <- traverse findExecutable (browser ^. #commands)
  inApps <- filterM doesFileExist (browser ^. #apps)
  let path = head (catMaybes onPath <> inApps)
  traverse_ (setEnv (browser ^. #variable)) path
  pure (browser, path)
