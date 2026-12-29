{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.ChatChangeSpec
  ( spec_chat_change
  ) where

import Primordial.Prelude

import System.Environment ( getExecutablePath )
import System.FilePath    ( takeDirectory
                          , (</>)
                          )
import Test.Hspec         ( Spec
                          , describe
                          , it
                          , shouldSatisfy
                          )

import qualified Data.ByteString as BS
import qualified Data.Text       as T

import Primordial.Run ( runProgram )

-- | Run the chat bot with scripted keys, answers to the approval screen and
-- model replies, returning every frame that was drawn.
chat :: [Text] -> [Text] -> [Text] -> IO Text
chat script answers replies = do
  src   <- decodeUtf8 <$> BS.readFile "examples/chat.prim"
  build <- takeDirectory . takeDirectory <$> getExecutablePath
  r <- runProgram src $ T.unlines
    [ "{ \"Terminal\": { \"interface\": \"tui\", \"implementation\": \"headless\", \"width\": 110, \"height\": 40,"
    , "  \"printFrames\": \"all\", \"script\": [" <> T.intercalate "," script <> "],"
    , "  \"answers\": [" <> T.intercalate "," (map quoted answers) <> "] },"
    , "  \"Chat\": { \"interface\": \"llm\", \"provider\": \"fake\", \"replies\": [" <> T.intercalate "," (map quoted replies) <> "] },"
    , "  \"Self\": { \"interface\": \"self\", \"approve\": \"Terminal\" },"
    , "  \"Compiler\": { \"interface\": \"compiler\", \"command\": [" <> show (build </> "primordial" </> "primordial") <> "] } }" ]
  pure (either ("FAILED: " <>) identity r)

quoted :: Text -> Text
quoted t = "\"" <> T.replace "\n" "\\n" (T.replace "\"" "\\\"" (T.replace "\\" "\\\\" t)) <> "\""

-- | Type a line and wait for the screen to show what should come of it.
say :: Text -> Text -> [Text]
say t shown = [ "{\"text\": " <> quoted t <> "}", quoted "Enter", "{\"until\": " <> quoted shown <> "}" ]

key :: Text -> Text
key = quoted

lastFrame :: Text -> Text
lastFrame = fromMaybe "" . lastMay . filter (not . T.null . T.strip) . T.splitOn "=====\n"

shows' :: Text -> Text -> IO ()
shows' out t = out `shouldSatisfy` T.isInfixOf t

lacks :: Text -> Text -> IO ()
lacks out t = out `shouldSatisfy` (not . T.isInfixOf t)

-- | A reply that changes how the user's lines are labelled.
relabel :: Text -> Text
relabel label = T.unlines
  [ "Sure:", "```haskell", "speaker : Role -> String", "speaker System = \"system: \""
  , "speaker User = \"" <> label <> "\"", "speaker Assistant = \"bot: \"", "```", "Done." ]

yes :: [Text]
yes = [ "Ctrl-Y" ]

spec_chat_change :: Spec
spec_chat_change = describe "the chat bot changing itself" $ do
  it "becomes the changed version, keeps the conversation and carries on" $ do
    out <- chat (say "hi" "bot: Hello!" <> say "/change call me john" "I have changed" <> say "more" "bot: Of course." <> [ key "Ctrl-C" ]) yes
      [ "Hello!", relabel "john: ", "Of course." ]
    -- the approval screen showed exactly the change
    shows' out "- speaker User = \"you: \"\n+ speaker User = \"john: \""
    let end = lastFrame out
    shows' end "john: hi"
    shows' end "bot: Hello!"
    shows' end "john: more"
    shows' end "bot: Of course."
  it "can change itself again afterwards" $ do
    out <- chat (say "hi" "bot: Hello!" <> say "/change call me john" "john: hi" <> say "/change call me jo" "jo: hi" <> [ key "Ctrl-C" ]) yes
      [ "Hello!", relabel "john: ", relabel "jo: " ]
    shows' out "- speaker User = \"john: \"\n+ speaker User = \"jo: \""
    shows' (lastFrame out) "jo: hi"
  it "lets the model fix what doesn't compile" $ do
    out <- chat (say "hi" "bot: Hello!" <> say "/change call me john" "I have changed" <> [ key "Ctrl-C" ]) yes
      [ "Hello!", "```\nspeaker : Role -> String\nspeaker User = nonsense\n```", relabel "john: " ]
    shows' (lastFrame out) "john: hi"
  it "gives up in the end, and gives the request back" $ do
    out <- chat (say "/change call me john" "I gave up" <> [ key "Ctrl-C" ]) yes [ "I would rather not." ]
    shows' (lastFrame out) "I gave up: I found no changed definitions"
    shows' (lastFrame out) "> /change call me john"
  it "stays as it is when the change is refused" $ do
    out <- chat (say "hi" "bot: Hello!" <> say "/change call me john" "was refused" <> [ key "Ctrl-C" ]) [ "Escape" ] [ "Hello!", relabel "john: " ]
    shows' (lastFrame out) "not changed: the change was refused"
    shows' (lastFrame out) "you: hi"
  it "goes back on /undo, until a message has been sent" $ do
    out <- chat (say "hi" "bot: Hello!" <> say "/change call me john" "I have changed" <> say "/undo" "wanted the old version" <> [ key "Ctrl-C" ]) yes [ "Hello!", relabel "john: " ]
    shows' out "john: hi"
    shows' (lastFrame out) "you: hi"
    shows' (lastFrame out) "declined: you wanted the old version back"
    out' <- chat (say "/change call me john" "I have changed" <> say "hi" "bot: Hello!" <> say "/undo" "nothing to undo" <> [ key "Ctrl-C" ]) yes [ relabel "john: ", "Hello!" ]
    shows' (lastFrame out') "there is nothing to undo"
    shows' (lastFrame out') "john: hi"
  it "goes back when the new version crashes on a key" $ do
    out <- chat (say "hi" "bot: Hello!" <> say "/change break backspace" "I have changed" <> [ key "Backspace", "{\"until\": \"not changed\"}", key "Ctrl-C" ]) yes
      [ "Hello!", "```\ndropLast : String -> String\ndropLast s = showInt (1 `div` 0)\n```" ]
    shows' (lastFrame out) "not changed: runtime error: divide by zero"
    shows' (lastFrame out) "you: hi"
  it "says so when it isn't set up to change" $ do
    src <- decodeUtf8 <$> BS.readFile "examples/chat.prim"
    r <- runProgram src "{ \"Terminal\": { \"interface\": \"tui\", \"implementation\": \"headless\", \"script\": [{\"text\": \"/change x\"}, \"Enter\", \"Ctrl-C\"] }, \"Chat\": { \"interface\": \"llm\", \"provider\": \"fake\" } }"
    r `shouldSatisfy` either (const False) (T.isInfixOf "I am not set up to change myself")
    either identity identity r `lacks` "panic"
