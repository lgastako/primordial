{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.EffSpec
  ( spec_chat
  , spec_chat_concurrent
  , spec_chat_streaming
  , spec_do
  , spec_endpoints
  , spec_host
  , spec_operations
  , spec_prelude
  , spec_streams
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

import Primordial.Own     ( compileModule
                          , compileProgram
                          )
import Primordial.Run     ( runMain
                          , runMainInside
                          , runNode
                          , runProgram
                          , runProgramInside
                          )

console :: Text
console = "{\"Out\": {\"interface\": \"console\"}}"

-- | Run a program with the "Out" console bound, given the
-- body of main after it has resolved the console as @out@.
withOut :: [Text] -> Text
withOut body = T.unlines $
  [ "main : Resolver -> Eff {Console, Llm} ()"
  , "main res = do"
  , "  r <- resolve res console \"Out\""
  , "  case r of"
  , "    Err _ -> pure ()"
  , "    Ok out -> do"
  ] <> map ("      " <>) body <>
  [ "outcome : Result ResolveError (Handle i) -> String"
  , "outcome (Ok _) = \"resolved\""
  , "outcome (Err (ResolveError e)) = e"
  ]

printed :: [Text] -> Text -> IO (Either Text Text)
printed body = runProgram (withOut body)

-- | The same, but the program can use what is private in the prelude.
printedInside :: [Text] -> Text -> IO (Either Text Text)
printedInside body = runProgramInside (withOut body)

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
      [ "import Handlers (ownOp)"
      , "count : Handle Console -> Int -> Eff {Console} ()"
      , "count out n = if n == 0 then consolePrint out \"done\" else do"
      , "  _ <- call (ownOp \"nothing\" wireCodec wireCodec) WNull"
      , "  count out (n - 1)"
      , "main : Resolver -> Eff {Console, Llm} ()"
      , "main res = do"
      , "  r <- resolve res console \"Out\""
      , "  case r of"
      , "    Err _ -> pure ()"
      , "    Ok out -> count out 20000" ]) console
      >>= (`shouldBe` Right "done")
  it "rejects an empty do block and one that ends in a bind" $ do
    compileProgram "t" "main : Int\nmain = do\n" `shouldSatisfy` isLeft
    compileProgram "t" "main : Eff r ()\nmain = do\n  x <- pure 1\n" `shouldSatisfy` isLeft
  it "rejects a main the host can't run, and says why" $ do
    compileProgram "t" "main : Int\nmain = 1\n"
      `shouldBe` Left "t: 'main' must have the type Resolver -> Eff r (), but it is Int"
    compileProgram "t" "other : Int\nother = 1\n" `shouldSatisfy` isLeft
    compileProgram "t" "main _ = pure ()\n" `shouldSatisfy` isRight
  it "rejects a refutable pattern in a bind, since it isn't exhaustive" $
    compileProgram "t" (T.unlines
      [ "main : Eff r Int"
      , "main = do"
      , "  Just x <- pure (Just 1)"
      , "  pure x" ]) `shouldSatisfy` isLeft

spec_endpoints :: Spec
spec_endpoints = describe "endpoints" $ do
  it "reports an unbound name as a Result, not a crash" $
    runProgram (T.unlines
      [ "main : Resolver -> Eff {Console, Llm} ()"
      , "main res = do"
      , "  bad <- resolve res console \"Missing\""
      , "  r <- resolve res console \"Out\""
      , "  case r of"
      , "    Err _ -> pure ()"
      , "    Ok out -> case bad of"
      , "      Err (ResolveError e) -> consolePrint out \"unbound\""
      , "      Ok _ -> consolePrint out \"bound?\"" ]) console
      >>= (`shouldBe` Right "unbound")
  it "reports an endpoint of the wrong interface" $
    runProgram (T.unlines
      [ "main : Resolver -> Eff {Console, Llm} ()"
      , "main res = do"
      , "  bad <- resolve res llm \"Out\""
      , "  r <- resolve res console \"Out\""
      , "  case r of"
      , "    Err _ -> pure ()"
      , "    Ok out -> case bad of"
      , "      Err _ -> consolePrint out \"wrong interface\""
      , "      Ok _ -> consolePrint out \"bound?\"" ]) console
      >>= (`shouldBe` Right "wrong interface")
  it "only lets a narrowed resolver resolve what it was narrowed to" $
    printed
      [ "small <- narrow res \"Other\""
      , "denied <- resolve small console \"Out\""
      , "consolePrint out (outcome denied)"
      , "prefix <- narrow res \"A*\""
      , "outer <- narrow prefix \"Out\""
      , "cannotWiden <- resolve outer console \"Out\""
      , "consolePrint out (outcome cannotWiden)"
      , "just <- narrow res \"O*\""
      , "allowed <- resolve just console \"Out\""
      , "consolePrint out (outcome allowed)"
      ] console >>= (`shouldBe` Right "access to Out is not allowed here\naccess to Out is not allowed here\nresolved")
  it "gives nothing to code that makes up its own handles and resolvers" $
    printedInside
      [ "consolePrint (Handle \"Out\") \"forged\""
      , "_ <- perform \"console.print\" (WObj [(\"endpoint\", WStr \"Out\"), (\"text\", WStr \"forged\")])"
      , "forged <- resolve (Resolver \"*\") console \"Out\""
      , "consolePrint out (outcome forged)"
      ] console >>= (`shouldBe` Right "not a valid resolver")

  it "doesn't let effects be compared, which would give away the handles in them" $
    for_ [ "consolePrint out \"a\" < consolePrint out \"b\"", "resolve res console \"a\" == resolve res console \"b\""
         , "forkTask intCodec (pure 1) == forkTask intCodec (pure 2)" ] $ \test ->
      printed [ "consolePrint out (if " <> test <> " then \"yes\" else \"no\")" ] console
        >>= (`shouldSatisfy` either ("the type 'Eff' has no instance of" `T.isInfixOf`) (const False))
  it "rejects a handle for another interface when compiling" $ do
    let program iface = compileProgram "t" (withOut
          [ "other <- resolve res " <> iface <> " \"Out\""
          , "case other of"
          , "  Err _ -> pure ()"
          , "  Ok h -> consolePrint h \"hi\"" ])
    program "console" `shouldSatisfy` isRight
    program "llm" `shouldSatisfy` either (T.isInfixOf "type mismatch") (const False)
  it "rejects a program that uses more than its type says" $
    compileProgram "t" (T.replace "{Console, Llm}" "{Llm}" (withOut ["consolePrint out \"hi\""]))
      `shouldSatisfy` either (T.isInfixOf "the effect Console is not allowed here") (const False)
  it "still checks a handle whose type was made up" $
    printedInside
      [ "model <- resolve res llm \"Chat\""
      , "case model of"
      , "  Err _ -> consolePrint out \"no model\""
      , "  Ok (Handle token) -> do"
      , "    consolePrint (Handle token) \"forged\""
      , "    consolePrint out \"done\"" ]
      "{\"Out\": {\"interface\": \"console\"}, \"Chat\": {\"interface\": \"llm\", \"provider\": \"fake\", \"replies\": []}}"
      >>= (`shouldBe` Right "done")

spec_operations :: Spec
spec_operations = describe "typed operations" $ do
  it "read back every request and response they write" $
    (>>= (`shouldBe` Right "[0]")) . runMainInside . T.unlines $
      [ "main : [String]"
      , "main = concat"
      , "  [ keeps consolePrintOp [(h, \"x\")] [()], keeps consoleReadLineOp [h] [Nothing, Just \"l\"]"
      , "  , keeps llmCompleteOp [(h, messages), (h, [])] [\"t\"], keeps llmStreamOp [(h, messages)] [LlmReply \"r\"]"
      , "  , keeps llmNextOp [LlmReply \"r\"] [LlmArrival [Thinking \"a\", Writing \"b\"] LlmMore, LlmArrival [] LlmFinished, LlmArrival [Writing \"c\"] (LlmCutOff \"e\")]"
      , "  , keeps tuiDrawOp [(h, widget)] [()], keeps tuiNextEventOp [h] [Key \"a\", Resize 3 4, Closed]"
      , "  , keeps compileSourceOp [(h, \"s\")] [Artifact \"a\"], keeps selfSourceOp [h] [Nothing, Just \"s\"]"
      , "  , keeps selfSwapOp [(h, (Artifact \"a\", (\"n\", WList [WNull, WInt 1])))] [()]"
      , "  , keeps selfConfirmOp [h] [()], keeps selfDeclineOp [(h, \"why\")] [()]"
      , "  , keeps selfVersionsOp [h] [[], [Version 1 (Artifact \"a\") \"w\" \"n\", Version 2 (Artifact \"b\") \"\" \"\"]]"
      , "  , keeps narrowOp [(Resolver \"r\", \"p\")] [Resolver \"s\"], keeps resolveOp [(Resolver \"r\", (llm, \"n\"))] [h] ]"
      , "messages = [Message System \"a\", Message User \"b\", Message Assistant \"c\"]"
      , "widget = Column [Lines [\"a\", \"b\"], StyledLines [(Plain, \"p\"), (Dim, \"d\")], StyledLines [(Plain, \"p\")], StyledLines [], Input \">\" \"t\", Rule, Status \"s\"]"
      , "h : Handle i"
      , "h = Handle \"h\""
      , "-- The name of an operation that changes a value, or nothing."
      , "keeps : (Eq req, Eq res) => Op r req res -> [req] -> [res] -> [String]"
      , "keeps (Op name request response) xs ys = if all (same request) xs && all (same response) ys then [] else [name]"
      , "same : Eq a => Codec a -> a -> Bool"
      , "same codec x = decodeWith codec (encodeWith codec x) == Ok x" ]
  it "give the response, or the host's reason why there is none" $
    telling
      [ "ok <- call consolePrintOp (out, \"hi\")"
      , "consolePrint out (told ok)"
      , "forged <- call consolePrintOp (Handle \"Out\", \"hi\")"
      , "consolePrint out (told forged)"
      , "unknown <- call (Op \"made.up\" wireCodec doneCodec) WNull"
      , "consolePrint out (told unknown)"
      , "wrong <- call (Op \"console.print\" (endpointAnd (oneField \"text\" stringCodec)) (answerCodec \"number\" intCodec)) (out, \"hi\")"
      , "consolePrint out (told (mapOk (\\_ -> ()) wrong))" ]
      >>= (`shouldBe` Right "hi\ndone\nnot a valid handle\nunknown operation made.up\nhi\nmalformed response from the host")
  it "can be started in the background, and collected from a Wire" $
    telling
      [ "missing <- spawn consolePrintOp (Handle \"Out\", \"hi\")"
      , "a <- awaitAny [missing]"
      , "consolePrint out (collected a)"
      , "task <- spawn consolePrintOp (out, \"hi\")"
      , "b <- awaitAny (case taskFromWire consolePrintOp (taskToWire task) of"
      , "  Just t -> [t]"
      , "  Nothing -> [])"
      , "consolePrint out (collected b)" ]
      >>= (`shouldBe` Right "not a valid handle\nhi\ndone")
  it "have the effects of their row when called or started" $ do
    let program use effects = compileProgram "t" (T.unlines
          [ "f : Handle Console -> Eff " <> effects <> " ()"
          , "f h = bindEff (" <> use <> " consolePrintOp (h, \"x\")) (\\_ -> pure ())"
          , "main : Resolver -> Eff r ()"
          , "main _ = pure ()" ])
        refused = either (T.isInfixOf "the effect Console is not allowed here") (const False)
    for_ ["call", "spawn"] $ \use -> do
      program use "{Console}" `shouldSatisfy` isRight
      program use "{Console, Llm}" `shouldSatisfy` isRight
      program use "{Llm}" `shouldSatisfy` refused
      program use "r" `shouldSatisfy` refused
  it "reject a request of the wrong type" $
    compileProgram "t" (withOut [ "_ <- call consolePrintOp (out, 1)", "pure ()" ])
      `shouldSatisfy` either (T.isInfixOf "type mismatch") (const False)
  where
    telling body = runProgramInside (withOut body <> T.unlines
      [ "told : Result OpError () -> String"
      , "told (Ok _) = \"done\""
      , "told (Err (OpError e)) = e"
      , "collected : Maybe (Result OpError ()) -> String"
      , "collected (Just r) = told r"
      , "collected Nothing = \"no task\"" ]) console

spec_prelude :: Spec
spec_prelude = describe "the prelude" $ do
  it "shows integers" $
    shows' (T.unlines
      [ "main : String"
      , "main = intercalate \",\" (map showInt [0, 7, 10, 305, 0 - 42])" ]) "\"0,7,10,305,-42\""
  it "converts strings to characters and back, through UTF-8" $
    shows' (T.unlines
      [ "main : (Int, (Int, String))"
      , "main = (stringLength \"h\\u{e9}llo \\u{1F600}\", (stringLength \"\\u{e9}\\u{1F600}\", pack (unpack \"caf\\u{e9}\")))" ])
      "[0,7,[0,2,\"caf\233\"]]"
  it "makes a to z upper case, and nothing else" $
    shows' "main : String\nmain = pack (map toUpper (unpack \"`az{ @AZ[ 09 \\u{e9}\\u{1F600}\"))" "\"`AZ{ @AZ[ 09 \233\128512\""
  it "splits lines" $
    shows' "main : [String]\nmain = splitLines \"a\\nbc\\n\\nd\"" "[1,\"a\",[1,\"bc\",[1,\"\",[1,\"d\",[0]]]]]"
  it "has the usual list functions" $
    shows' (T.unlines
      [ "main : ([Int], (Int, ([Int], [Int])))"
      , "main = (map (\\x -> x * x) [1, 2, 3], (foldl (+) 0 [1, 2, 3, 4], (take 2 (reverse [1, 2, 3]), drop 2 [1, 2, 3] ++ [9])))" ])
      "[0,[1,1,[1,4,[1,9,[0]]]],[0,10,[0,[1,3,[1,2,[0]]],[1,3,[1,9,[0]]]]]]"
  it "has folds that can be combined" $
    shows' (T.unlines
      [ "main : (Int, (String, (Maybe Int, Maybe Int)))"
      , "main = (foldList (bothFolds (\\s n -> s * 10 + n) foldSum foldCount) [1, 2, 3], (foldList joined [\"a\", \"bc\"], (foldList foldLast [1, 2], foldList foldLast [])))"
      , "joined = mapFold (\\t -> t <> \"!\") (mapFoldInput (\\t -> \"-\" <> t) (mapMaybeFold (\\t -> if t == \"-a\" then Nothing else Just t) foldText))" ])
      "[0,63,[0,\"-bc!\",[0,[1,2],[0]]]]"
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
      "[ {\"text\": \"hi\"}, \"Enter\", {\"until\": \"help?\"}, {\"until\": \"\\n\\n>\"}, {\"text\": \"again\"}, \"Enter\", {\"until\": \"thing.\"}, {\"until\": \"\\n\\n>\"}, \"Ctrl-C\" ]" fakeModel
    r `shouldBe` Right (T.intercalate "\n"
      [ "you: hi", "", "bot: Hello! How can I help?", "", "you: again", ""
      , "bot: Sure thing.", "" ]
      <> "\n" <> T.replicate 36 "\x2500" <> "\n\n>")
  it "lets you edit what you type, and ignores an empty message" $ do
    src <- chatSource
    r <- runProgram src $ chatBindings
      "[ \"Enter\", {\"text\": \"abc\"}, \"Backspace\", \"Left\", \"Enter\", {\"until\": \"help?\"}, {\"until\": \"\\n\\n>\"}, \"Ctrl-D\" ]" fakeModel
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
      "[ {\"text\": \"hi\"}, \"Enter\", {\"until\": \"error: the model is asleep\"}, {\"text\": \"x\"}, \"Ctrl-C\" ]"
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

-- | Bindings for the chat bot with a wide terminal that prints every screen, and
-- a model that sends its replies in pieces.
streaming :: Text -> Text -> Text
streaming script replies = T.unlines
  [ "{ \"Terminal\": { \"interface\": \"tui\", \"implementation\": \"headless\", \"printFrames\": \"all\","
  , "                  \"width\": 70, \"height\": 12, \"script\": " <> script <> " },"
  , "  \"Chat\": { \"interface\": \"llm\", \"provider\": \"fake\", \"replies\": " <> replies <> " } }" ]

spec_chat_streaming :: Spec
spec_chat_streaming = describe "the chat bot while a reply arrives" $ do
  it "shows the thinking, then the text below it, and keeps both on the screen" $ do
    src <- chatSource
    -- the status line is empty when the reply is complete
    r <- runProgram src $ streaming
      "[ {\"text\": \"hi\"}, \"Enter\", {\"until\": \"(thinking) hmm\"}, {\"until\": \"bot: Hel\"}, {\"until\": \"\\n\\n>\"}, \"Ctrl-C\" ]"
      "[[ {\"thinking\": \"hmm\"}, {\"wait\": 150}, \"Hel\", {\"wait\": 150}, \"lo\" ]]"
    let frames = either (: []) (T.splitOn "=====\n") r
        showing t = filter (T.isInfixOf t) frames
        end = lastDef "" frames
    showing "(thinking) hmm" `shouldSatisfy` any (T.isInfixOf " thinking... 3 characters (Esc cancels)")
    showing "bot: Hel\n" `shouldSatisfy` any (T.isInfixOf " writing... 3 characters (Esc cancels)")
    showing "bot: Hel" `shouldSatisfy` all (T.isInfixOf "(thinking) hmm\n\nbot: ")
    end `shouldSatisfy` T.isInfixOf "(thinking) hmm\n\nbot: Hello\n"
    end `shouldSatisfy` (not . T.isInfixOf "characters")
  it "cancels a reply that is half written, and gives the question back" $ do
    src <- chatSource
    r <- runProgram src $ streaming
      "[ {\"text\": \"hi\"}, \"Enter\", {\"until\": \"bot: Hel\"}, \"Escape\", {\"until\": \"cancelled\"}, \"Ctrl-C\" ]"
      "[[ \"Hel\", {\"wait\": 60000}, \"lo\" ]]"
    let end = either identity (lastDef "" . T.splitOn "=====\n") r
    end `shouldSatisfy` T.isInfixOf "> hi"
    end `shouldSatisfy` (not . T.isInfixOf "bot:")
  it "reports a reply that was cut off as an error" $ do
    src <- chatSource
    r <- runProgram src $ streaming
      "[ {\"text\": \"hi\"}, \"Enter\", {\"until\": \"error: too long\"}, \"Ctrl-C\" ]"
      "[[ \"Hel\", {\"error\": \"too long\"} ]]"
    r `shouldSatisfy` isRight

-- | A program that prints a model's reply piece by piece.
readsReply :: [Text]
readsReply =
  [ "readOn : Handle Console -> Stream {Llm} LlmError String -> Eff {Console, Llm} ()"
  , "readOn out End = consolePrint out \"end\""
  , "readOn out (Failed (LlmError e)) = consolePrint out (\"failed: \" <> e)"
  , "readOn out (Next s rest) = do"
  , "  consolePrint out s"
  , "  readOn out rest"
  , "readOn out (Wait next) = do"
  , "  t <- next"
  , "  r <- awaitAny [t]"
  , "  case r of"
  , "    Nothing -> consolePrint out \"no such task\""
  , "    Just more -> readOn out more"
  , "label : Piece -> String"
  , "label (Thinking s) = \"thinking \" <> s"
  , "label (Writing s) = \"writing \" <> s"
  ]

spec_streams :: Spec
spec_streams = describe "streams" $ do
  let reads' stream = T.unlines (T.lines (withOut
        [ "l <- resolve res llm \"Chat\""
        , "case l of"
        , "  Err _ -> pure ()"
        , "  Ok llm -> do"
        , "    s <- " <> stream
        , "    readOn out (mapStream label s)" ]) <> readsReply)
      model replies = "{\"Out\": {\"interface\": \"console\"}, \"Chat\": {\"interface\": \"llm\", \"provider\": \"fake\", \"replies\": [" <> replies <> "]}}"
  it "deliver a reply in pieces, and its end" $
    runProgram (reads' "llmStream llm []") (model "[{\"thinking\": \"a\"}, \"b\", {\"wait\": 60}, \"c\"]")
      >>= (`shouldBe` Right "thinking a\nwriting b\nwriting c\nend")
  it "deliver a failure after what came before it" $
    runProgram (reads' "llmStream llm []") (model "[\"b\", {\"error\": \"cut off\"}]")
      >>= (`shouldBe` Right "writing b\nfailed: cut off")
  it "fail when the endpoint is not one for language models" $
    runProgramInside (reads' "llmStream ((\\(Handle token) -> Handle token) out) []") (model "\"a\"")
      >>= (`shouldBe` Right "failed: a handle for console, not llm")
  it "can be folded, up to the end or a failure" $ do
    let folded = T.replace "readOn out (mapStream label s)" "bindEff (foldStream (mapFoldInput label (bothFolds (\\t n -> t <> showInt n) foldText foldCount)) s) (\\r -> consolePrint out (told r))" (reads' "llmStream llm []")
          <> T.unlines
            [ "told : Maybe (Result LlmError String) -> String"
            , "told (Just (Ok t)) = t"
            , "told (Just (Err (LlmError e))) = \"failed: \" <> e"
            , "told Nothing = \"no such task\"" ]
    runProgram folded (model "[\"a\", {\"wait\": 60}, \"b\"]") >>= (`shouldBe` Right "writing awriting b2")
    runProgram folded (model "[\"a\", {\"error\": \"cut off\"}]") >>= (`shouldBe` Right "failed: cut off")
  it "can be stopped" $
    runProgram (T.replace "readOn out (mapStream label s)" "bindEff (stopStream s) (\\_ -> consolePrint out \"stopped\")" (reads' "llmStream llm []"))
      (model "[\"b\", {\"wait\": 60000}]")
      >>= (`shouldBe` Right "stopped")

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
        runNode "--test" ("--test-timeout=60000" : map ("host/test/" <>) (sort files))
