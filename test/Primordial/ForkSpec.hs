{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.ForkSpec
  ( spec_forks
  ) where

import Primordial.Prelude

import Test.Hspec ( Spec
                  , describe
                  , it
                  , shouldBe
                  , shouldSatisfy
                  )

import qualified Data.Text as T

import Primordial.Run ( runProgram )

-- | A console and models that take a while, for waiting.
bindings :: Text
bindings = T.unlines
  [ "{ \"Out\": { \"interface\": \"console\" },"
  , "  \"Short\": { \"interface\": \"llm\", \"provider\": \"fake\", \"delayMs\": 60, \"replies\": [\"a\"] },"
  , "  \"Long\": { \"interface\": \"llm\", \"provider\": \"fake\", \"delayMs\": 250, \"replies\": [\"a\"] } }" ]

-- | A program given the body of main, which can use @res@, @say text@, and
-- @short@ and @long@, which wait.
program :: [Text] -> Text
program body = T.unlines $
  [ "import Handlers (ownOp)"
  , "main : Resolver -> Eff {Console, Llm} ()"
  , "main res = do"
  , "  a <- resolve res console \"Out\""
  , "  b <- resolve res llm \"Short\""
  , "  c <- resolve res llm \"Long\""
  , "  case (a, b, c) of"
  , "    (Ok out, Ok s, Ok l) -> go res (consolePrint out) (pause s) (pause l)"
  , "    _ -> pure ()"
  , "pause : Handle Llm -> Eff {Llm} ()"
  , "pause h = mapEff (\\_ -> ()) (llmComplete h [])"
  , "collect : Task (Result OpError a) -> Eff r (Maybe a)"
  , "collect t = mapEff (\\r -> r `andThen` (\\x -> fromOk Nothing (mapOk Just x))) (awaitAny [t])"
  , "told : Maybe String -> String"
  , "told = fromMaybe \"nothing\""
  , "go : Resolver -> (String -> Eff {Console} ()) -> Eff {Llm} () -> Eff {Llm} () -> Eff {Console, Llm} ()"
  , "go res say short long = do" ] <> map ("  " <>) body

runs :: [Text] -> IO (Either Text Text)
runs body = runProgram (program body) bindings

spec_forks :: Spec
spec_forks = describe "forks" $ do
  it "go on while the program does something else, and give a result" $
    runs
      [ "t <- forkTask stringCodec (do"
      , "  say \"fork 1\""
      , "  short"
      , "  say \"fork 2\""
      , "  short"
      , "  pure \"result\")"
      , "say \"main 1\""
      , "long"
      , "say \"main 2\""
      , "r <- collect t"
      , "say (told r)" ]
      >>= (`shouldBe` Right "main 1\nfork 1\nfork 2\nmain 2\nresult")
  it "can be waited for along with other tasks, and collected once" $
    runs
      [ "slow <- forkTask stringCodec (bindEff long (\\_ -> pure \"slow\"))"
      , "fast <- forkTask stringCodec (bindEff short (\\_ -> pure \"fast\"))"
      , "first <- awaitAny [slow, fast]"
      , "say (told (first `andThen` (\\x -> fromOk Nothing (mapOk Just x))))"
      , "again <- collect fast"
      , "say (told again)"
      , "last <- collect slow"
      , "say (told last)" ]
      >>= (`shouldBe` Right "fast\nnothing\nslow")
  it "pass on their results exactly" $
    runs
      [ "t <- forkTask wireCodec (pure (WObj [(\"k\", WInt 9007199254740993), (\"k\", WStr (pack [chr 55296]))]))"
      , "r <- collect t"
      , "say (case r of"
      , "  Just (WObj [(\"k\", WInt n), (\"k\", WStr s)]) -> showInt n <> \" \" <> (if s == pack [chr 55296] then \"same\" else \"different\")"
      , "  _ -> \"wrong\")" ]
      >>= (`shouldBe` Right "9007199254740993 same")
  it "can start tasks and forks" $
    runs
      [ "t <- forkTask stringCodec (do"
      , "  inner <- forkTask stringCodec (bindEff short (\\_ -> pure \"inner\"))"
      , "  r <- collect inner"
      , "  pure (told r <> \", outer\"))"
      , "r <- collect t"
      , "say (told r)" ]
      >>= (`shouldBe` Right "inner, outer")
  it "take what they have started with them when they are cancelled" $
    runs
      [ "t <- forkTask stringCodec (do"
      , "  _ <- forkTask stringCodec (do"
      , "    short"
      , "    say \"inner\""
      , "    pure \"\")"
      , "  short"
      , "  say \"outer\""
      , "  pure \"\")"
      , "_ <- forkTask stringCodec (do"
      , "  short"
      , "  say \"other\""
      , "  pure \"\")"
      , "_ <- resolve res console \"\""   -- gives the forks a turn
      , "_ <- resolve res console \"\""
      , "_ <- resolve res console \"\""
      , "cancelTask t"
      , "long"
      , "r <- collect t"
      , "say (told r)" ]
      >>= (`shouldBe` Right "other\nnothing")
  it "leave what they have started running when they end" $
    runs
      [ "t <- forkTask wireCodec (mapEff taskToWire (forkTask stringCodec (do"
      , "  short"
      , "  say \"inner\""
      , "  pure \"from inner\")))"
      , "r <- collect t"
      , "case r `andThen` taskFromWire (ownOp \"\" wireCodec stringCodec) of"
      , "  Nothing -> say \"no task\""
      , "  Just inner -> bindEff (collect inner) (\\x -> say (told x))" ]
      >>= (`shouldBe` Right "inner\nfrom inner")
  it "end the program when they trap" $
    runs
      [ "_ <- forkTask intCodec (mapEff (\\_ -> 1 `div` 0) (say (showInt (1 `div` 0))))"
      , "long"
      , "say \"unreachable\"" ]
      >>= (`shouldBe` Left "primordial: runtime error: divide by zero")
  it "end with the program" $
    runs
      [ "_ <- forkTask stringCodec (do"
      , "  short"
      , "  say \"unreachable\""
      , "  pure \"\")"
      , "say \"done\"" ] >>= (`shouldBe` Right "done")
  it "take many steps without a deep stack" $
    runs
      [ "t <- forkTask intCodec (count 20000)"
      , "r <- collect t"
      , "say (showInt (fromMaybe 0 r))"
      , "where"
      , "  count n = if n == 0 then pure 7 else bindEff (call (ownOp \"nothing\" wireCodec wireCodec) WNull) (\\_ -> count (n - 1))" ]
      >>= (`shouldBe` Right "7")
  it "let a program go on reading keys while they perform several requests" $ do
    r <- runProgram typing (T.replace "{ \"Out\": { \"interface\": \"console\" }," (T.unlines
      [ "{ \"Terminal\": { \"interface\": \"tui\", \"implementation\": \"headless\", \"width\": 30, \"height\": 3, \"printFrames\": \"all\","
      , "  \"script\": [\"a\", {\"until\": \"a, 1\"}, \"b\", {\"until\": \"ab, 2\"}, \"c\", {\"until\": \"abc, done\"}, \"q\"] }," ]) bindings)
    r `shouldSatisfy` either (const False) (T.isInfixOf "abc, done")
  where
    -- Shows what has been typed and how far the fork is, which it says on the way.
    typing = T.unlines
      [ "data Msg = Typed Event | Progress String"
      , "main : Resolver -> Eff {Tui, Llm} ()"
      , "main res = do"
      , "  a <- resolve res tui \"Terminal\""
      , "  b <- resolve res llm \"Short\""
      , "  case (a, b) of"
      , "    (Ok t, Ok s) -> do"
      , "      keys <- tuiNextEventTask t"
      , "      work <- steps s 1"
      , "      loop t s \"\" \"0\" (mapTask Typed keys) [work]"
      , "    _ -> pure ()"
      , "steps : Handle Llm -> Int -> Eff {Llm} (Task Msg)"
      , "steps s n = mapEff (mapTask (\\r -> Progress (fromOk \"error\" r))) (forkTask stringCodec (do"
      , "  _ <- llmComplete s []"
      , "  _ <- llmComplete s []"
      , "  pure (if n == 3 then \"done\" else showInt n)))"
      , "loop : Handle Tui -> Handle Llm -> String -> String -> Task Msg -> [Task Msg] -> Eff {Tui, Llm} ()"
      , "loop t s typed progress keys work = do"
      , "  tuiDraw t (Status (typed <> \", \" <> progress))"
      , "  woken <- awaitAny (keys :: work)"
      , "  case woken of"
      , "    Just (Typed (Key \"q\")) -> pure ()"
      , "    Just (Typed (Key k)) -> do"
      , "      next <- tuiNextEventTask t"
      , "      loop t s (typed <> k) progress (mapTask Typed next) work"
      , "    Just (Progress p) -> if p == \"done\" then loop t s typed p keys [] else do"
      , "      next <- steps s (if p == \"1\" then 2 else 3)"
      , "      loop t s typed p keys [next]"
      , "    _ -> pure ()" ]
