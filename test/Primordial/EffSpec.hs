{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.EffSpec
  ( spec_chat
  , spec_chat_concurrent
  , spec_do
  , spec_endpoints
  , spec_host
  , spec_prelude
  ) where

import Primordial.Prelude

import System.Directory   ( listDirectory )
import System.Environment ( setEnv )
import Test.Hspec         ( Spec
                          , describe
                          , it
                          , shouldBe
                          , shouldSatisfy
                          )

import qualified Data.ByteString as BS
import qualified Data.Text       as T

import Primordial.Compile ( compileModule
                          , compileProgram
                          )
import Primordial.Run     ( runMain
                          , runNode
                          , runProgram
                          )

console :: Text
console = "{\"Out\": {\"interface\": \"console\"}}"

-- | Run @main : Resolver -> Eff ()@ with the "Out" console bound, given the
-- body of main after it has resolved the console as @out@.
withOut :: [Text] -> Text
withOut body = T.unlines $
  [ "main : Resolver -> Eff ()"
  , "main res = do"
  , "  r <- resolve res \"console\" \"Out\""
  , "  case r of"
  , "    Err _ -> pure ()"
  , "    Ok out -> do"
  ] <> map ("      " <>) body <>
  [ "outcome : Result ResolveError Handle -> String"
  , "outcome (Ok _) = \"resolved\""
  , "outcome (Err (ResolveError e)) = e"
  ]

printed :: [Text] -> Text -> IO (Either Text Text)
printed body = runProgram (withOut body)

shows' :: Text -> Text -> IO ()
shows' src expected = runMain src >>= (`shouldBe` Right expected)

spec_do :: Spec
spec_do = describe "do notation" $ do
  it "sequences effects in order" $
    printed [ "consolePrint out \"one\"", "consolePrint out \"two\"" ] console
      >>= (`shouldBe` Right "one\ntwo")
  it "binds results, with let and wildcard statements" $
    printed
      [ "n <- pure 20"
      , "let m = n + 1"
      , "_ <- pure ()"
      , "consolePrint out (showInt (m * 2))"
      ] console >>= (`shouldBe` Right "42")
  it "binds with a pattern" $
    printed
      [ "(a, b) <- pure (1, 2)"
      , "consolePrint out (showInt (a + b))"
      ] console >>= (`shouldBe` Right "3")
  it "loops without growing the stack" $
    runProgram (T.unlines
      [ "count : Handle -> Int -> Eff ()"
      , "count out n = if n == 0 then consolePrint out \"done\" else do"
      , "  _ <- perform \"nothing\" WNull"
      , "  count out (n - 1)"
      , "main : Resolver -> Eff ()"
      , "main res = do"
      , "  r <- resolve res \"console\" \"Out\""
      , "  case r of"
      , "    Err _ -> pure ()"
      , "    Ok out -> count out 20000" ]) console
      >>= (`shouldBe` Right "done")
  it "rejects an empty do block and one that ends in a bind" $ do
    compileProgram "t" "main : Int\nmain = do\n" `shouldSatisfy` isLeft
    compileProgram "t" "main : Eff ()\nmain = do\n  x <- pure 1\n" `shouldSatisfy` isLeft
  it "rejects a main the host can't run, and says why" $ do
    compileProgram "t" "main : Int\nmain = 1\n"
      `shouldBe` Left "t: 'main' must have the type Resolver -> Eff (), but it is Int"
    compileProgram "t" "other : Int\nother = 1\n" `shouldSatisfy` isLeft
    compileProgram "t" "main _ = pure ()\n" `shouldSatisfy` isRight
  it "rejects a refutable pattern in a bind, since it isn't exhaustive" $
    compileProgram "t" (T.unlines
      [ "main : Eff Int"
      , "main = do"
      , "  Just x <- pure (Just 1)"
      , "  pure x" ]) `shouldSatisfy` isLeft

spec_endpoints :: Spec
spec_endpoints = describe "endpoints" $ do
  it "reports an unbound name as a Result, not a crash" $
    runProgram (T.unlines
      [ "main : Resolver -> Eff ()"
      , "main res = do"
      , "  bad <- resolve res \"console\" \"Missing\""
      , "  r <- resolve res \"console\" \"Out\""
      , "  case r of"
      , "    Err _ -> pure ()"
      , "    Ok out -> case bad of"
      , "      Err (ResolveError e) -> consolePrint out \"unbound\""
      , "      Ok _ -> consolePrint out \"bound?\"" ]) console
      >>= (`shouldBe` Right "unbound")
  it "reports an endpoint of the wrong interface" $
    runProgram (T.unlines
      [ "main : Resolver -> Eff ()"
      , "main res = do"
      , "  bad <- resolve res \"llm\" \"Out\""
      , "  r <- resolve res \"console\" \"Out\""
      , "  case r of"
      , "    Err _ -> pure ()"
      , "    Ok out -> case bad of"
      , "      Err _ -> consolePrint out \"wrong interface\""
      , "      Ok _ -> consolePrint out \"bound?\"" ]) console
      >>= (`shouldBe` Right "wrong interface")
  it "only lets a narrowed resolver resolve what it was narrowed to" $
    printed
      [ "small <- narrow res \"Other\""
      , "denied <- resolve small \"console\" \"Out\""
      , "consolePrint out (outcome denied)"
      , "prefix <- narrow res \"A*\""
      , "outer <- narrow prefix \"Out\""
      , "cannotWiden <- resolve outer \"console\" \"Out\""
      , "consolePrint out (outcome cannotWiden)"
      , "just <- narrow res \"O*\""
      , "allowed <- resolve just \"console\" \"Out\""
      , "consolePrint out (outcome allowed)"
      ] console >>= (`shouldBe` Right "access to Out is not allowed here\naccess to Out is not allowed here\nresolved")
  it "gives nothing to code that makes up its own handles and resolvers" $
    printed
      [ "consolePrint (Handle \"Out\") \"forged\""
      , "_ <- perform \"console.print\" (WObj [(\"endpoint\", WStr \"Out\"), (\"text\", WStr \"forged\")])"
      , "forged <- resolve (Resolver \"*\") \"console\" \"Out\""
      , "consolePrint out (outcome forged)"
      ] console >>= (`shouldBe` Right "not a valid resolver")

spec_prelude :: Spec
spec_prelude = describe "the prelude" $ do
  it "shows integers" $
    shows' (T.unlines
      [ "main : String"
      , "main = intercalate \",\" (map showInt [0, 7, 10, 305, 0 - 42])" ]) "\"0,7,10,305,-42\""
  it "converts strings to characters and back, through UTF-8" $
    shows' (T.unlines
      [ "main : (Int, (Int, String))"
      , "main = (stringLength \"h\\u{e9}llo \\u{1F600}\", (primStrLen \"\\u{e9}\\u{1F600}\", pack (unpack \"caf\\u{e9}\")))" ])
      "[0,7,[0,6,\"caf\233\"]]"
  it "splits lines" $
    shows' "main : [String]\nmain = splitLines \"a\\nbc\\n\\nd\"" "[1,\"a\",[1,\"bc\",[1,\"\",[1,\"d\",[0]]]]]"
  it "has the usual list functions" $
    shows' (T.unlines
      [ "main : ([Int], (Int, ([Int], [Int])))"
      , "main = (map (\\x -> x * x) [1, 2, 3], (foldl (+) 0 [1, 2, 3, 4], (take 2 (reverse [1, 2, 3]), drop 2 [1, 2, 3] ++ [9])))" ])
      "[0,[1,1,[1,4,[1,9,[0]]]],[0,10,[0,[1,3,[1,2,[0]]],[1,3,[1,9,[0]]]]]]"
  it "looks things up" $
    shows' (T.unlines
      [ "main : (Maybe Int, (Bool, Bool))"
      , "main = (lookup \"b\" [(\"a\", 1), (\"b\", 2)], (elem 3 [1, 2, 3], isPrefixOf [1, 2] [1, 2, 3]))" ])
      "[0,[1,2],[0,[1],[1]]]"

chatSource :: IO Text
chatSource = decodeUtf8 <$> BS.readFile "examples/chat.prim"

-- | Bindings for the chat bot: a scripted terminal and a fake model.
chatBindings :: Text -> Text -> Text
chatBindings script model = T.unlines
  [ "{ \"Terminal\": { \"interface\": \"tui\", \"implementation\": \"headless\","
  , "                  \"width\": 36, \"height\": 12, \"script\": " <> script <> " },"
  , "  \"Chat\": " <> model <> " }" ]

fakeModel :: Text
fakeModel = "{ \"interface\": \"llm\", \"provider\": \"fake\", \"replies\": [\"Hello! How can I help?\", \"Sure thing.\"] }"

spec_chat :: Spec
spec_chat = describe "the chat bot" $ do
  it "shows the conversation as it goes" $ do
    src <- chatSource
    r <- runProgram src $ chatBindings
      "[ {\"text\": \"hi\"}, \"Enter\", {\"wait\": 30}, {\"text\": \"again\"}, \"Enter\", {\"wait\": 30}, \"Ctrl-C\" ]" fakeModel
    r `shouldBe` Right (T.intercalate "\n"
      [ "you: hi", "", "bot: Hello! How can I help?", "", "you: again", ""
      , "bot: Sure thing.", "" ]
      <> "\n" <> T.replicate 36 "\x2500" <> "\n\n>")
  it "lets you edit what you type, and ignores an empty message" $ do
    src <- chatSource
    r <- runProgram src $ chatBindings
      "[ \"Enter\", {\"text\": \"abc\"}, \"Backspace\", \"Left\", \"Enter\", {\"wait\": 30}, \"Ctrl-D\" ]" fakeModel
    r `shouldSatisfy` either (const False) (T.isInfixOf "you: ab\n")
    r `shouldSatisfy` either (const False) (not . T.isInfixOf "you: abc")
  it "clears the input line on Ctrl-U" $ do
    src <- chatSource
    r <- runProgram src $ chatBindings
      "[ {\"text\": \"oops\"}, \"Ctrl-U\", {\"text\": \"ok\"}, \"Ctrl-D\" ]" fakeModel
    r `shouldSatisfy` either (const False) (T.isInfixOf "> ok")
    r `shouldSatisfy` either (const False) (not . T.isInfixOf "oops")
  it "shows a failing model as an error and carries on" $ do
    src <- chatSource
    r <- runProgram src $ chatBindings
      "[ {\"text\": \"hi\"}, \"Enter\", {\"wait\": 30}, {\"text\": \"x\"}, \"Ctrl-C\" ]"
      "{ \"interface\": \"llm\", \"provider\": \"fake\", \"fail\": \"the model is asleep\" }"
    r `shouldSatisfy` either (const False) (T.isInfixOf "error: the model is asleep")
    r `shouldSatisfy` either (const False) (T.isInfixOf "> x")
  it "talks to an Ollama-shaped server through the binding alone" $ do
    -- the same program, with a different binding: no recompilation
    src <- chatSource
    r <- runProgram src $ chatBindings
      "[ {\"text\": \"hi\"}, \"Enter\", {\"wait\": 300}, \"Ctrl-C\" ]"
      "{ \"interface\": \"llm\", \"provider\": \"ollama\", \"baseUrl\": \"http://127.0.0.1:1\", \"model\": \"m\" }"
    r `shouldSatisfy` either (const False) (T.isInfixOf "error: could not reach")

-- | A model that takes a while to answer.
slowModel :: Text
slowModel = "{ \"interface\": \"llm\", \"provider\": \"fake\", \"delayMs\": 150, \"replies\": [\"Finally.\"] }"

spec_chat_concurrent :: Spec
spec_chat_concurrent = describe "the chat bot while the model is thinking" $ do
  it "keeps taking keystrokes while it waits, and shows the reply when it comes" $ do
    src <- chatSource
    r <- runProgram src $ chatBindings
      "[ {\"text\": \"hi\"}, \"Enter\", {\"text\": \"ab\"}, {\"wait\": 400}, \"Ctrl-C\" ]" slowModel
    r `shouldSatisfy` either (const False) (T.isInfixOf "bot: Finally.")
    r `shouldSatisfy` either (const False) (T.isInfixOf "> ab")
  it "cancels a request on Escape and gives the question back to edit" $ do
    src <- chatSource
    r <- runProgram src $ chatBindings
      "[ {\"text\": \"hi\"}, \"Enter\", \"Escape\", {\"wait\": 400}, \"Ctrl-C\" ]" slowModel
    r `shouldSatisfy` either (const False) (not . T.isInfixOf "bot:")
    r `shouldSatisfy` either (const False) (T.isInfixOf "cancelled")
    r `shouldSatisfy` either (const False) (T.isInfixOf "> hi")
  it "can be quit while a request is in flight" $ do
    src <- chatSource
    r <- runProgram src $ chatBindings
      "[ {\"text\": \"hi\"}, \"Enter\", \"Ctrl-C\" ]" slowModel
    r `shouldSatisfy` either (const False) (T.isInfixOf "thinking")

spec_host :: Spec
spec_host = describe "the JavaScript host" $
  it "passes its own tests (layout, keys, ANSI terminal, LLM adapters, wire)" $ do
    setEnv "NODE_NO_WARNINGS" "1"
    r <- compileAndRunHostTests
    r `shouldBe` Right ()

-- | Run @node --test host/test@ with a compiled module for the wire test.
compileAndRunHostTests :: IO (Either Text ())
compileAndRunHostTests = do
  let trivial = "main : Int\nmain = 0\n"
  out <- runWithWasm trivial
  pure (void out)
  where
    runWithWasm src = case compileModule "wire" src of
      Left e -> pure (Left e)
      Right bytes -> do
        BS.writeFile "host/test/.wire.wasm" bytes
        setEnv "WIRE_TEST_WASM" "host/test/.wire.wasm"
        files <- filter (".test.mjs" `isSuffixOf`) <$> listDirectory "host/test"
        runNode "--test" (map ("host/test/" <>) (sort files))
