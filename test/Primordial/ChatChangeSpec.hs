{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.ChatChangeSpec
  ( spec_chat_change
  ) where

import Primordial.Prelude

import Data.UUID.V4       ( nextRandom )
import System.Directory   ( getTemporaryDirectory
                          , removePathForcibly
                          )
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

import Primordial.Run ( runProgram
                      , runProgramWith
                      )

-- | Run the chat bot with scripted keys, answers to the approval screen and
-- model replies, returning every frame that was drawn.
chat :: [Text] -> [Text] -> [Text] -> IO Text
chat = chatWith identity Nothing []

-- | The same, after an edit to the source, with a directory to keep versions in
-- and more arguments for the host.
chatWith :: (Text -> Text) -> Maybe FilePath -> [[Char]] -> [Text] -> [Text] -> [Text] -> IO Text
chatWith edit versions args script answers replies =
  chatJson edit versions args script answers (map quoted replies)

-- | The same as 'chat', with the replies in JSON, so that they can be in pieces.
chatReplying :: [Text] -> [Text] -> [Text] -> IO Text
chatReplying = chatJson identity Nothing []

chatJson :: (Text -> Text) -> Maybe FilePath -> [[Char]] -> [Text] -> [Text] -> [Text] -> IO Text
chatJson edit versions args script answers replies = do
  src   <- edit . decodeUtf8 <$> BS.readFile "examples/chat.prim"
  build <- takeDirectory . takeDirectory <$> getExecutablePath
  r <- runProgramWith args src $ T.unlines
    [ "{ \"Terminal\": { \"interface\": \"tui\", \"implementation\": \"headless\", \"width\": 110, \"height\": 40,"
    , "  \"printFrames\": \"all\", \"script\": [" <> T.intercalate "," script <> "],"
    , "  \"answers\": [" <> T.intercalate "," (map quoted answers) <> "] },"
    , "  \"Chat\": { \"interface\": \"llm\", \"provider\": \"fake\", \"replies\": [" <> T.intercalate "," replies <> "] },"
    , "  \"Self\": { \"interface\": \"self\", \"approve\": \"Terminal\"" <> kept <> " },"
    , "  \"Compiler\": { \"interface\": \"compiler\", \"with\": \"own\", \"command\": [" <> show (build </> "primordial" </> "primordial") <> "] } }" ]
  pure (either ("FAILED: " <>) identity r)
  where
    kept = maybe "" (\dir -> ", \"versions\": " <> show dir) versions

-- | A directory of its own to keep versions in.
withVersions :: (FilePath -> IO a) -> IO a
withVersions act = do
  tmp  <- getTemporaryDirectory
  uuid <- nextRandom
  let dir = tmp </> ("primordial-versions-" <> show uuid)
  act dir `finally` removePathForcibly dir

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
  it "can define a name of the prelude, with an import at the top" $ do
    out <- chat (say "hi" "bot: Hello!" <> say "/change call me john" "I have changed" <> [ key "Ctrl-C" ]) yes
      [ "Hello!", T.unlines [ "```", "import Prelude hiding (identity)", "", "identity : String -> String", "identity s = s <> \": \"", ""
          , "speaker : Role -> String", "speaker System = \"system: \"", "speaker User = identity \"john\"", "speaker Assistant = \"bot: \"", "```" ] ]
    shows' (lastFrame out) "john: hi"
  it "can put a part of itself in a module, and change that later" $ do
    let modules = T.replace "speaker role" "Speakers.speaker role" . T.replace "\ntype Powers =" "\nimport Speakers\n\ntype Powers =" . moved
        -- the definitions of the example, with speaker in a module at the end
        moved src = let (before, after) = T.breakOn "speaker : Role -> String" src
                    in before <> "module Speakers (speaker) where\n\n" <> after
        change reply = chatWith modules Nothing [] (say "hi" "bot: Hello!" <> say "/change call me john" "I have changed" <> [ key "Ctrl-C" ]) yes [ "Hello!", reply ]
        john = T.unlines [ "speaker : Role -> String", "speaker System = \"system: \"", "speaker User = \"john: \"", "speaker Assistant = \"bot: \"" ]
    -- under the header, without one, and with one that exports something new
    for_ [ "```\nmodule Speakers\n\n" <> john <> "```"
         , "```\n" <> john <> "```"
         , "```\nmodule Speakers (speaker, extra) where\n\nextra : Int\nextra = 1\n\n" <> john <> "```\nand\n```\nblank : String -> Bool\nblank line = stringLength line + 1 == Speakers.extra\n```" ] $ \reply -> do
      out <- change reply
      shows' (lastFrame out) "john: hi"
      shows' out "module Speakers (speaker"
    -- or make the module
    out <- chat (say "hi" "bot: Hello!" <> say "/change call me john" "I have changed" <> [ key "Ctrl-C" ]) yes
      [ "Hello!", T.unlines [ "```", "import Names (me)", "", "speaker : Role -> String", "speaker System = \"system: \"", "speaker User = me"
          , "speaker Assistant = \"bot: \"", "", "module Names (me) where", "", "me : String", "me = \"john: \"", "```" ] ]
    shows' out "+ module Names (me) where"
    shows' (lastFrame out) "john: hi"
  it "has to say what to do with a new constructor where there is a catch-all" $ do
    let withMood src = src <> T.unlines [ "", "data Mood = Happy | Sad", "", "mood : Mood -> String", "mood Happy = \":)\"", "mood _ = \":(\"" ]
        type'   = [ "data Mood = Happy | Sad | Bored" ]
        named   = [ "mood : Mood -> String", "mood Happy = \":)\"", "mood Bored = \":|\"", "mood _ = \":(\"" ]
        block ls = T.unlines ([ "```" ] <> ls <> [ "```" ])
        try' shown = chatWith withMood Nothing [] (say "/change get bored" shown <> [ key "Ctrl-C" ]) yes
    silent <- try' "I gave up" [ block type' ]
    shows' silent "'Bored' is new in the type Mood"
    silent `lacks` "The program wants to replace itself"
    out <- try' "I have changed" [ block type', block (type' <> named) ]
    shows' out "+ mood Bored = \":|\""
  it "can replace an instance of a class, also if its variables are called something else" $ do
    let withClass src = T.replace "speaker User = \"you: \"" "speaker User = label [User]" src <> T.unlines
          [ "", "class Label a where", "  label : a -> String", "", "instance Label Role where", "  label _ = \"you: \"", ""
          , "instance Label a => Label [a] where", "  label xs = concatMap' label xs", ""
          , "concatMap' : (a -> String) -> [a] -> String", "concatMap' f xs = concatStrings (map f xs)" ]
    out <- chatWith withClass Nothing [] (say "hi" "bot: Hello!" <> say "/change call me john" "I have changed" <> [ key "Ctrl-C" ]) yes
      [ "Hello!", T.unlines [ "```", "instance Label Role where", "  label _ = \"john\"", ""
          , "instance (Label b) => Label [b] where", "  label xs = concatMap' label xs <> \": \"", "```" ] ]
    shows' (lastFrame out) "john: hi"
  it "keeps what the model thought on the screen, too" $ do
    out <- chatReplying (say "hi" "bot: Hello!" <> say "/change call me john" "I have changed" <> [ key "Ctrl-C" ]) yes
      [ "[{\"thinking\": \"hmm\"}, \"Hello!\"]", quoted (relabel "john: ") ]
    shows' (lastFrame out) "john: hi\n\n(thinking) hmm\n\nbot: Hello!"
  it "can change itself again afterwards" $ do
    out <- chat (say "hi" "bot: Hello!" <> say "/change call me john" "john: hi" <> say "/change call me jo" "jo: hi" <> [ key "Ctrl-C" ]) (yes <> yes)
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
  it "goes back to an earlier version from the list" $ do
    out <- chat (say "hi" "bot: Hello!" <> say "/change call me john" "john: hi" <> say "/change call me jo" "jo: hi"
                 <> say "/versions" "3. " <> say "7" "There is no version 7" <> say "2" "john: hi" <> say "/versions" "4. " <> [ key "Escape", key "Ctrl-C" ])
                [ "Ctrl-Y", "Ctrl-Y", "Ctrl-Y" ] [ "Hello!", relabel "john: ", relabel "jo: " ]
    shows' out ".prim\n2. "
    shows' out "  call me john\n"
    shows' out "  call me jo\n"
    shows' out "  version 2 again\n"
    shows' out "- speaker User = \"jo: \"\n+ speaker User = \"john: \""
    shows' (lastFrame out) "john: hi"
  it "asks before going back, too" $ do
    out <- chat (say "/change call me john" "I have changed" <> say "/versions" "2. " <> say "1" "was refused" <> say "hi" "bot: Hello!" <> [ key "Ctrl-C" ])
                [ "Ctrl-Y", "Escape" ] [ relabel "john: ", "Hello!" ]
    shows' (lastFrame out) "john: hi"
  it "is still changed when it is started again" $ withVersions $ \dir -> do
    let runs args = chatWith identity (Just dir) args
        hello     = say "hi" "bot: Hello!" <> [ key "Ctrl-C" ]
    _   <- runs [] (say "/change call me john" "I have changed" <> [ key "Ctrl-C" ]) yes [ relabel "john: " ]
    out <- runs [] hello [] [ "Hello!" ]
    shows' (lastFrame out) "john: hi"
    -- an earlier one can be asked for, and is then what it starts from
    old <- runs [ "--version", "1" ] hello [] [ "Hello!" ]
    shows' (lastFrame old) "you: hi"
    old' <- runs [] hello [] [ "Hello!" ]
    shows' (lastFrame old') "you: hi"
    none <- runs [ "--version", "9" ] hello [] []
    shows' none "FAILED: primordial: there is no version 9; there are:\n  1. "
    shows' none "  call me john\n"
  it "does not keep a change that was undone or failed" $ withVersions $ \dir -> do
    let runs = chatWith identity (Just dir) []
    _   <- runs (say "/change call me john" "I have changed" <> say "/undo" "wanted the old version" <> [ key "Ctrl-C" ]) yes [ relabel "john: " ]
    out <- runs (say "hi" "bot: Hello!" <> say "/versions" "1. " <> [ key "Ctrl-C" ]) [] [ "Hello!" ]
    shows' out "you: hi"
    lastFrame out `lacks` "2. "
  it "starts from the file again once that has been edited" $ withVersions $ \dir -> do
    let hello = say "hi" "bot: Hello!" <> [ key "Ctrl-C" ]
        edit  = T.replace "speaker User = \"you: \"" "speaker User = \"me: \""
    _   <- chatWith identity (Just dir) [] (say "/change call me john" "I have changed" <> [ key "Ctrl-C" ]) yes [ relabel "john: " ]
    out <- chatWith edit (Just dir) [] hello [] [ "Hello!" ]
    shows' (lastFrame out) "me: hi"
  it "says how to get out of a change that breaks starting" $ withVersions $ \dir -> do
    let runs = chatWith identity (Just dir)
    _    <- runs [] (say "/change break main" "I have changed" <> [ key "Ctrl-C" ]) yes
              [ "```\nmain : Resolver -> Eff r ()\nmain res = if 1 `div` 0 == 0 then pure () else pure ()\n```" ]
    out  <- runs [] [ key "Ctrl-C" ] [] []
    shows' out "divide by zero\n(next time the program starts from version 2; use --version N to start from another, or --fresh"
    out' <- runs [ "--fresh" ] (say "hi" "bot: Hello!" <> [ key "Ctrl-C" ]) [] [ "Hello!" ]
    shows' (lastFrame out') "you: hi"
  it "says so when it isn't set up to change" $ do
    src <- decodeUtf8 <$> BS.readFile "examples/chat.prim"
    r <- runProgram src "{ \"Terminal\": { \"interface\": \"tui\", \"implementation\": \"headless\", \"script\": [{\"text\": \"/change x\"}, \"Enter\", \"Ctrl-C\"] }, \"Chat\": { \"interface\": \"llm\", \"provider\": \"fake\" } }"
    r `shouldSatisfy` either (const False) (T.isInfixOf "I am not set up to change myself")
    either identity identity r `lacks` "panic"
