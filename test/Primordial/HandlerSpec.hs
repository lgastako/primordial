{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.HandlerSpec
  ( spec_handlers
  ) where

import Primordial.Prelude

import Test.Hspec ( Spec
                  , describe
                  , it
                  , shouldBe
                  , shouldSatisfy
                  )

import qualified Data.ByteString as BS
import qualified Data.Text       as T

import Primordial.Compile ( compileProgram )
import Primordial.Run     ( runProgram )

bindings :: Text
bindings = T.unlines
  [ "{ \"Out\": { \"interface\": \"console\" },"
  , "  \"Chat\": { \"interface\": \"llm\", \"provider\": \"fake\", \"delayMs\": 60 },"     -- echoes
  , "  \"Long\": { \"interface\": \"llm\", \"provider\": \"fake\", \"delayMs\": 250, \"replies\": [\"long\"] } }" ]

-- | A program given the body of main, which can use @res@, @out@ (a console), and @chat@
-- and @long@ (models), and the definitions here.
program :: [Text] -> Text
program body = T.unlines $
  [ "import Handlers (Clause, handling, implementLlm, on, ownHandle, ownOp)"
  , "main : Resolver -> Eff {Console, Llm} ()"
  , "main res = do"
  , "  a <- resolve res console \"Out\""
  , "  b <- resolve res llm \"Chat\""
  , "  c <- resolve res llm \"Long\""
  , "  case (a, b, c) of"
  , "    (Ok out, Ok chat, Ok long) -> go res out chat long"
  , "    _ -> pure ()"
  , "ask : Handle Llm -> String -> Eff {Llm} String"
  , "ask h text = mapEff told (llmComplete h [Message User text])"
  , "told : Result LlmError String -> String"
  , "told (Ok t) = t"
  , "told (Err (LlmError e)) = \"error: \" <> e"
  , "-- Changes the text of a request, and of its response."
  , "around : String -> [Clause {Llm}]"
  , "around s = [on llmCompleteOp (\\(h, ms) -> mapEff (mapOk (\\t -> t <> s)) (call llmCompleteOp (h, map (edit s) ms)))]"
  , "edit : String -> Message -> Message"
  , "edit s (Message role t) = Message role (s <> t)"
  , "go : Resolver -> Handle Console -> Handle Llm -> Handle Llm -> Eff {Console, Llm} ()"
  , "go res out chat long = do" ] <> map ("  " <>) body

runs :: [Text] -> IO (Either Text Text)
runs body = runProgram (program body) bindings

prints :: [Text] -> Text -> IO ()
prints body expected = runs body >>= (`shouldBe` Right expected)

spec_handlers :: Spec
spec_handlers = describe "handlers" $ do
  it "change requests and responses, and leave other operations alone" $
    [ "handling (around \"!\") (bindEff (ask chat \"hi\") (consolePrint out))" ]
      `prints` "echo: !hi!"
  it "can be put around each other, and don't handle what they do themselves" $
    [ "handling (around \"1\") (handling (around \"2\") (bindEff (ask chat \"hi\") (consolePrint out)))" ]
      `prints` "echo: 12hi12"
  it "can answer in place of the host, or fail like it" $
    [ "let answer = on llmCompleteOp (\\(_, ms) -> pure (case ms of"
    , "      [Message _ \"fail\"] -> Err (OpError \"no\")"
    , "      _ -> Ok (showInt (length ms))))"
    , "a <- handling [answer] (ask (ownHandle \"made up\") \"x\")"
    , "b <- handling [answer] (ask chat \"fail\")"
    , "consolePrint out (a <> \", \" <> b)" ]
      `prints` "1, error: no"
  it "give an error for a request that they can't read" $
    [ "r <- handling [on asked (\\n -> pure (Ok n))] (call asking (WStr \"x\"))"
    , "consolePrint out (case r of"
    , "  Ok w -> fromMaybe \"no error\" (wireField \"error\" w `andThen` wireString)"
    , "  Err _ -> \"refused\")"
    , "where"
    , "  asked : Op r Int Int"
    , "  asked = ownOp \"number\" intCodec intCodec"
    , "  asking : Op r Wire Wire"
    , "  asking = ownOp \"number\" wireCodec wireCodec" ]
      `prints` "expected a number"
  it "can't pass for the host's: neither their handles nor their operations" $
    [ "a <- call consolePrintOp (ownHandle \"Out\", \"forged\")"
    , "consolePrint out (said a)"
    , "b <- call printing (WObj [])"
    , "consolePrint out (said b)"
    , "c <- handling [on printing (\\_ -> pure (Err (OpError \"handled\")))] (call consolePrintOp (out, \"hi\"))"
    , "consolePrint out (said c)"
    , "where"
    , "  printing : Op {Console} Wire ()"
    , "  printing = ownOp \"console.print\" wireCodec doneCodec"
    , "  said r = case r of"
    , "    Ok _ -> \"done\""
    , "    Err (OpError e) -> e" ]
      `prints` "not a valid handle\nunknown operation own.console.print\nhi\ndone"
  it "handle operations that are started as tasks, which then hold up nothing" $
    [ "handling (around \"!\") (do"
    , "  t <- llmCompleteTask long [Message User \"\"]"
    , "  a <- ask chat \"meanwhile\""
    , "  consolePrint out a"
    , "  r <- awaitAny [t]"
    , "  consolePrint out (fromMaybe \"no task\" (mapMaybeText r)))"
    , "where"
    , "  mapMaybeText r = r `andThen` (\\x -> Just (told x))" ]
      `prints` "echo: !meanwhile!\nlong!"
  it "stop what a task is doing when it is cancelled" $
    [ "let slowly = on llmCompleteOp (\\(h, ms) -> do"
    , "      a <- call llmCompleteOp (h, ms)"
    , "      consolePrint out \"unreachable\""
    , "      pure a)"
    , "handling [slowly] (do"
    , "  t <- llmCompleteTask chat []"
    , "  cancelTask t)"
    , "a <- ask long \"\""
    , "consolePrint out a" ]
      `prints` "long"
  it "handle what is done in a fork" $
    [ "t <- handling (around \"!\") (forkTask stringCodec (ask chat \"hi\"))"
    , "r <- awaitAny [t]"
    , "consolePrint out (case r of"
    , "  Just (Ok text) -> text"
    , "  _ -> \"no result\")" ]
      `prints` "echo: !hi!"
  it "can provide endpoints of their own, by name" $
    [ "let named = on resolveOp (\\(r, (iface, name)) ->"
    , "      if name == \"Mine\" then pure (Ok (ownHandle \"mine\")) else call resolveOp (r, (iface, name)))"
    , "let mine = on consolePrintOp (\\(h, text) ->"
    , "      call consolePrintOp (if h == ownHandle \"mine\" then (out, \"mine: \" <> text) else (h, text)))"
    , "handling [named, mine] (do"
    , "  a <- resolve res console \"Mine\""
    , "  b <- resolve res console \"Out\""
    , "  c <- resolve res console \"Missing\""
    , "  case (a, b, c) of"
    , "    (Ok x, Ok y, Err _) -> bindEff (consolePrint x \"1\") (\\_ -> consolePrint y \"2\")"
    , "    _ -> consolePrint out \"wrong\")" ]
      `prints` "mine: 1\n2"
  it "can take the place of an endpoint altogether, which removes its effect" $ do
    let program' effects = program
          [ "text <- alone"
          , "consolePrint out text"
          , "where"
          , "  alone : Eff " <> effects <> " String"
          , "  alone = implementLlm (\\_ -> pure (Ok \"a\")) (\\_ -> pure (Ok (LlmReply \"b\")))"
          , "    (\\(LlmReply t) -> pure (Ok (LlmArrival [Writing t] LlmFinished))) (use (ownHandle \"\") (ownHandle \"\"))" ]
          <> T.unlines
          [ "use : Handle Llm -> Handle Console -> Eff {Llm} String"
          , "use h _ = do"
          , "  a <- ask h \"\""
          , "  s <- llmStream h []"
          , "  b <- foldStream (mapFoldInput (\\p -> case p of"
          , "    Writing t -> t"
          , "    Thinking t -> t) foldText) s"
          , "  pure (a <> (case b of"
          , "    Just (Ok t) -> t"
          , "    _ -> \"failed\"))" ]
    runProgram (program' "{}") bindings >>= (`shouldBe` Right "ab")
    -- what isn't implemented is still there
    compileProgram "t" (T.replace "Eff {Llm} String\nuse h _ = do\n" "Eff {Llm, Console} String\nuse h o = do\n  consolePrint o \"\"\n" (program' "{}"))
      `shouldSatisfy` either (T.isInfixOf "the effect Console is not allowed here") (const False)
  it "handle many operations without a deep stack" $
    [ "n <- handling [on tick (\\n -> pure (Ok (n + 1)))] (count 0)"
    , "consolePrint out (showInt n)"
    , "where"
    , "  tick : Op r Int Int"
    , "  tick = ownOp \"tick\" intCodec intCodec"
    , "  count n = if n == 200000 then pure n else bindEff (call tick n) (\\r -> count (fromOk 0 r))" ]
      `prints` "200000"
  it "don't freeze the chat bot, whichever of its operations they change" $ do
    chat <- decodeUtf8 <$> BS.readFile "examples/chat.prim"
    ("\nmain res = " `T.isInfixOf` chat) `shouldBe` True
    let src = T.replace "main res = " "main res = handling shouting (bot res)\n\nshouting : [Clause {Llm}]\nshouting = [on llmNextOp (\\r -> mapEff (mapOk (\\(LlmArrival ps e) -> LlmArrival (map loud ps) e)) (call llmNextOp r))]\n\nloud : Piece -> Piece\nloud _ = Writing \"HELLO\"\n\nbot : Resolver -> Eff Powers ()\nbot res = " chat
        importing = "import Handlers (Clause, handling, on)\n"
        model = "\"Chat\": { \"interface\": \"llm\", \"provider\": \"fake\", \"replies\": [[{\"wait\": 150}, \"hello\"], [{\"wait\": 60000}, \"never\"]] } }"
    r <- runProgram (importing <> src) $ T.unlines
      [ "{ \"Terminal\": { \"interface\": \"tui\", \"implementation\": \"headless\", \"printFrames\": \"all\", \"width\": 70, \"height\": 12,"
      , "  \"script\": [ {\"text\": \"hi\"}, \"Enter\", {\"text\": \"typed\"}, {\"until\": \"bot: HELLO\"}, {\"until\": \"\\n\\n> typed\"}, \"Enter\", {\"text\": \"more\"}, \"Escape\", {\"until\": \"cancelled\"}, \"Ctrl-C\" ] },"
      , "  " <> model ]
    let frames = either (: []) (T.splitOn "=====\n") r
        (waiting, answered) = break (T.isInfixOf "bot: HELLO") frames
    -- it was typed while the reply was on its way
    waiting `shouldSatisfy` any (T.isInfixOf "> typed")
    answered `shouldSatisfy` (not . null)
    lastDef "" frames `shouldSatisfy` T.isInfixOf "> typedmore"
  it "wrap a language model in the example" $ do
    src <- decodeUtf8 <$> BS.readFile "examples/handlers.prim"
    r <- runProgram src "{ \"Out\": { \"interface\": \"console\" }, \"Chat\": { \"interface\": \"llm\", \"provider\": \"fake\", \"replies\": [[\"hello \", {\"wait\": 60}, \"there\"]] } }"
    T.filter (/= '\n') <$> r `shouldBe` Right "What do you want to know?(asking, with 1 message)HELLO THERE"
