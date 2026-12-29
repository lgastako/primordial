{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Programs in a web page, served by @primordial serve@. This needs Chromium
-- (or Chrome), and is reported as pending where there is none.
module Primordial.BrowserSpec
  ( test_browser
  ) where

import Primordial.Prelude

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
test_browser = localOption TreatPendingAsSuccess <$> testSpec "programs in a web page" spec

spec :: Spec
spec =
  it "run, change themselves and can be stopped (host/test/browser/check.mjs)" $ do
    found <- findChromium
    case found of
      Nothing -> pendingWith "SKIPPED: Chromium isn't installed, so nothing was tested in a browser"
      Just chromium -> do
        build <- takeDirectory . takeDirectory <$> getExecutablePath
        setEnv "CHROMIUM" chromium
        setEnv "PRIMORDIAL" (build </> "primordial" </> "primordial")
        r <- runNode "--test" ["host/test/browser/check.mjs"]
        void r `shouldBe` Right ()

findChromium :: IO (Maybe FilePath)
findChromium = do
  onPath <- traverse findExecutable
    ["chromium", "chromium-browser", "google-chrome", "google-chrome-stable"]
  inApps <- filterM doesFileExist
    [ "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
    , "/Applications/Chromium.app/Contents/MacOS/Chromium"
    ]
  pure (head (catMaybes onPath <> inApps))
