{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.SwapSpec
  ( spec_swap
  ) where

import Primordial.Prelude

import System.Environment ( getExecutablePath )
import System.FilePath    ( takeDirectory
                          , (</>)
                          )
import Test.Hspec         ( Spec
                          , describe
                          , it
                          , shouldBe
                          , shouldSatisfy
                          )

import qualified Data.ByteString as BS
import qualified Data.Text       as T

import Primordial.Run ( runProgram )

-- | Bindings with everything a program needs to replace itself. The compiler
-- is the executable built along with this test suite.
bindings :: IO Text
bindings = do
  build <- takeDirectory . takeDirectory <$> getExecutablePath
  pure $ T.unlines
    [ "{ \"Out\": { \"interface\": \"console\" }, \"Self\": { \"interface\": \"self\", \"approve\": false },"
    , "  \"Slow\": { \"interface\": \"llm\", \"provider\": \"fake\", \"delayMs\": 100, \"replies\": [\"the reply\"] },"
    , "  \"Compiler\": { \"interface\": \"compiler\", \"with\": \"own\", \"command\": ["
        <> show (build </> "primordial" </> "primordial") <> "] } }" ]

runs :: Text -> IO (Either Text Text)
runs src = bindings >>= runProgram src

-- | Resolves an endpoint or ends the program quietly.
need :: [Text]
need =
  [ "need : Resolver -> Iface i -> String -> (Handle i -> Eff r ()) -> Eff r ()"
  , "need res iface name k = do"
  , "  r <- resolve res iface name"
  , "  case r of"
  , "    Ok h -> k h"
  , "    Err (ResolveError e) -> pure ()"
  ]

-- | A program that compiles another one and swaps to it, handing over the
-- given state, and says what happened if it is still there afterwards.
swapTo :: Text -> Text -> Text
swapTo handed = swapWith [] handed []

swapWith :: [Text] -> Text -> [Text] -> Text -> Text
swapWith before handed after new = T.unlines $ need <>
  [ "main : Resolver -> Eff {Console, Self, Compiler, Llm} ()"
  , "main res = need res console \"Out\" (\\out -> need res self \"Self\" (\\self -> need res compiler \"Compiler\" (\\c -> go res out self c)))"
  , "go : Resolver -> Handle Console -> Handle Self -> Handle Compiler -> Eff {Console, Self, Compiler, Llm} ()"
  , "go res out self c = do" ] <> map ("  " <>) before <>
  [ "  r <- compileSource c new"
  , "  case r of"
  , "    Err (CompileError e) -> consolePrint out (\"not compiled: \" <> e)"
  , "    Ok artifact -> do"
  , "      SwapError e <- selfSwap self artifact (" <> handed <> ")"
  , "      consolePrint out (\"old: \" <> e)" ] <> map ("      " <>) after <>
  [ "new : String"
  , "new = \"" <> T.concatMap escape new <> "\"" ]
  where
    escape = \c -> case c of
      '"'  -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      _    -> T.singleton c

-- | A new version, given the body of its @resume@ in terms of @out@, @self@,
-- @res@ and @state@.
version :: [Text] -> Text
version body = T.unlines $ need <>
  [ "main : Resolver -> Eff {Console, Self, Compiler, Llm} ()"
  , "main _ = pure ()"
  , "resume : Resolver -> Wire -> Eff {Console, Self, Compiler, Llm} ()"
  , "resume res state = need res console \"Out\" (\\out -> need res self \"Self\" (\\self -> go res out self state))"
  , "go : Resolver -> Handle Console -> Handle Self -> Wire -> Eff {Console, Self, Compiler, Llm} ()"
  , "go res out self state = do" ] <> map ("  " <>) body

spec_swap :: Spec
spec_swap = describe "hot swapping" $ do
  it "runs the example, which rewrites its own source and keeps its total" $ do
    src <- decodeUtf8 <$> BS.readFile "examples/swap.prim"
    runs src >>= (`shouldBe` Right "counting by 1: 1 2 3\ncounting by 10: 13 23 33\ndone")
  it "hands the state over exactly, also a string that isn't valid UTF-8" $
    runs (swapTo "WObj [(\"k\", WInt 9007199254740993), (\"k\", WList [WNull, WBool True]), (\"\\u{e9}\", WStr (pack [chr 55296, 'A']))]"
      (version
        [ "selfConfirm self"
        , "consolePrint out (case state of"
        , "  WObj [(\"k\", WInt n), (\"k\", WList [WNull, WBool True]), (k, WStr s)] ->"
        , "    showInt n <> \" \" <> k <> \" \" <> (if s == pack [chr 55296, 'A'] then \"same\" else \"different\")"
        , "  _ -> \"wrong\")" ]))
      >>= (`shouldBe` Right "9007199254740993 \233 same")
  describe "goes back to the old version when the new one" $ do
    let fails what body expected = it what $
          runs (swapTo "WInt 1" (version body)) >>= (`shouldBe` Right expected)
    fails "crashes at once" [ "consolePrint out (showInt (1 `div` 0))" ]
      "old: runtime error: divide by zero"
    fails "crashes after it has done something" [ "consolePrint out \"new\"", "consolePrint out (showInt (1 `div` 0))" ]
      "new\nold: runtime error: divide by zero"
    fails "recurses too deeply" [ "consolePrint out (showInt (length2 (replicate 100000000 1)))", "where", "  length2 xs = case xs of", "    [] -> 0", "    _ :: r -> 1 + length2 r" ]
      "old: runtime error: stack overflow (recursion too deep)"
    it "computes for ever" $ do
      b <- T.replace "\"approve\": false" "\"approve\": false, \"trialTimeoutMs\": 300" <$> bindings
      r <- runProgram (swapTo "WInt 1" (version [ "consolePrint out \"new\"", "consolePrint out (showInt (spin 0))", "where", "  spin n = if n < 0 then n else spin (n + 1)" ])) b
      r `shouldBe` Right "new\nold: it was still computing after 0.3 s"
    fails "declines the state" [ "selfDecline self \"not this\"", "consolePrint out \"unreachable\"" ]
      "old: the new version declined: not this"
    fails "ends before confirming" [ "consolePrint out \"new\"" ]
      "new\nold: the new version ended before it confirmed"
  it "stays with the old version when the new one has no resume" $
    runs (swapTo "WNull" "main : Resolver -> Eff r ()\nmain _ = pure ()\n")
      >>= (`shouldBe` Right "old: the new version has no 'resume : Resolver -> Wire -> Eff r ()'")
  it "stays with the old version when the state can't be evaluated" $
    runs (swapTo "WInt (1 `div` 0)" (version [ "selfConfirm self" ]))
      >>= (`shouldBe` Right "old: runtime error: divide by zero")
  it "gives the program the compiler's errors" $ do
    r <- runs (swapTo "WNull" "main : Resolver -> Eff r ()\nmain _ = nonsense\n")
    r `shouldSatisfy` either (const False) (T.isPrefixOf "not compiled: program.prim:2:10")
    r' <- runs (swapTo "WNull" "main _ = pure ()\nresume : Int\nresume = 1\n")
    r' `shouldSatisfy` either (const False) (T.isInfixOf "'resume' must have the type Resolver -> Wire -> Eff r (), but it is Int")
  it "does not go back once the new version has confirmed" $ do
    r <- runs (swapTo "WNull" (version [ "selfConfirm self", "consolePrint out (showInt (1 `div` 0))" ]))
    r `shouldBe` Left "primordial: runtime error: divide by zero"
  it "refuses an artifact that was not compiled here" $
    runs (T.replace "selfSwap self artifact" "selfSwap self (Artifact \"abc\")" (swapTo "WNull" (version [ "selfConfirm self" ])))
      >>= (`shouldBe` Right "old: no such artifact")
  it "keeps background tasks running across a swap" $
    runs (swapWith askFirst "taskToWire task" []
      (version ([ "selfConfirm self" ] <> collect "new: "))) >>= (`shouldBe` Right "new: the reply")
  it "gives a task back when the version that consumed it fails" $
    runs (swapWith askFirst "taskToWire task" [ "reply <- awaitAny [task]", "consolePrint out (\"old: \" <> shown reply)" ]
      (version (collect "new: ")) <> T.unlines shownDef)
      >>= (`shouldBe` Right "new: the reply\nold: the new version ended before it confirmed\nold: the reply")
  it "leaves a stream with the old version, which reads on if the new one fails" $ do
    b <- withReply "[\"a\", {\"wait\": 100}, \"b\", {\"wait\": 100}, \"c\"]"
    runProgram (swapWith openStream "taskToWire task" [ "text <- textOf (Wait (pure task))", "consolePrint out (\"old: \" <> text)" ]
      (version (collectPiece <> [ "consolePrint out (\"new: \" <> text)" ]) <> T.unlines textOf) <> T.unlines textOf) b
      >>= (`shouldBe` Right "new: a, then no stream\nold: the new version ended before it confirmed\nold: abc")
  it "stops the stream of the old version once the new one has confirmed" $ do
    b <- withReply "[{\"wait\": 60000}, \"a\"]"
    runProgram (swapWith openStream "taskToWire task" []
      (version ([ "selfConfirm self" ] <> collectPiece <> [ "consolePrint out (\"new: \" <> text)" ]) <> T.unlines textOf)) b
      >>= (`shouldBe` Right "new: , then cancelled")
  describe "with forks" $ do
    it "pauses them during the trial, and they carry on after a rollback" $
      runs (ticking "WNull" [ "_ <- awaitAny [ticks]", "pure ()" ]
        (version (waitSlow <> [ "consolePrint out \"new\"" ])))
        >>= (`shouldBe` Right "tick 1\nnew\ntick 2\nold: the new version ended before it confirmed")
    it "stops them when the new version confirms" $
      runs (ticking "WNull" []
        (version ([ "selfConfirm self" ] <> waitSlow <> waitSlow <> [ "consolePrint out \"new\"" ])))
        >>= (`shouldBe` Right "tick 1\nnew")
    it "does not hand one over" $ do
      -- The fork must still be waiting when the program ends, however slow the machine is.
      b <- T.replace "\"delayMs\": 100" "\"delayMs\": 60000" <$> bindings
      runProgram (ticking "WList [taskToWire ticks]" [] (version [ "selfConfirm self" ])) b
        >>= (`shouldBe` Right "tick 1\nold: the state has a fork in it, which can't be handed over because its code is this version's")
    it "goes back when one of the new version traps or computes for ever" $ do
      let forking body = swapTo "WNull" (version ([ "_ <- forkTask stringCodec (" <> body <> ")" ] <> waitSlow <> [ "pure ()" ]))
      runs (forking "consolePrint out (showInt (1 `div` 0)) `bindEff` (\\_ -> pure \"\")")
        >>= (`shouldBe` Right "old: runtime error: divide by zero")
      b <- T.replace "\"approve\": false" "\"approve\": false, \"trialTimeoutMs\": 300" <$> bindings
      runProgram (forking "let spin n = if n < 0 then n else spin (n + 1) in consolePrint out (showInt (spin 0)) `bindEff` (\\_ -> pure \"\")") b
        >>= (`shouldBe` Right "old: it was still computing after 0.3 s")
    it "does not let one confirm" $
      runs (swapTo "WNull" (version
        [ "t <- forkTask doneCodec (mapEff (fromOk ()) (call selfConfirmOp self))"
        , "_ <- awaitAny [t]"
        , "pure ()" ])) >>= (`shouldBe` Right "old: the new version ended before it confirmed")
  describe "under a handler" $ do
    let under op = "import Handlers (handling, on)\n" <> T.replace "(\\c -> go res out self c)" ("(\\c -> handling [on " <> op <> " (call " <> op <> ")] (go res out self c))")
          (swapWith askFirst "taskToWire task" [] (version ([ "selfConfirm self" ] <> collect "new: ")))
    it "hands over a task for an operation that isn't handled" $
      runs (under "consoleReadLineOp") >>= (`shouldBe` Right "new: the reply")
    it "refuses to hand over one that is, because that is a fork" $
      runs (under "llmCompleteOp") >>= (`shouldSatisfy` either (const False) (T.isPrefixOf "old: the state has a fork in it"))
  where
    -- Swaps while a fork waits that has printed once, and will do so again.
    ticking handed after new = T.replace swapping (T.unlines (map ("      " <>) ticks) <> swapping) (swapWith [] handed after new)
      where swapping = "      SwapError e <- selfSwap"
    ticks =
      [ "slow <- resolve res llm \"Slow\""
      , "ticks <- forkTask stringCodec (do"
      , "  consolePrint out \"tick 1\""
      , "  _ <- case slow of"
      , "    Ok llm -> llmComplete llm []"
      , "    Err _ -> pure (Ok \"\")"
      , "  consolePrint out \"tick 2\""
      , "  pure \"\")"
      , "_ <- narrow res \"a\""   -- these give the fork a turn
      , "_ <- narrow res \"b\""
      , "_ <- narrow res \"c\"" ]
    waitSlow =
      [ "slow <- resolve res llm \"Slow\""
      , "_ <- case slow of"
      , "  Ok llm -> llmComplete llm []"
      , "  Err _ -> pure (Ok \"\")"
      , "_ <- pure ()" ]
    withReply reply = T.replace "\"the reply\"" reply . T.replace "\"delayMs\": 100, " "" <$> bindings
    openStream =
      [ "slow <- resolve res llm \"Slow\""
      , "stream <- case slow of"
      , "  Ok llm -> llmStream llm []"
      , "  Err _ -> pure End"
      , "task <- case stream of"
      , "  Wait next -> next"
      , "  _ -> mapEff (mapTask (\\_ -> End)) (spawn consoleReadLineOp out)" ]
    -- The new version gets the task, but not the stream it is for.
    collectPiece =
      [ "text <- textOf (case taskFromWire llmNextOp state of"
      , "  Just t -> Wait (pure (mapTask arrived t))"
      , "  Nothing -> End)" ]
    textOf =
      [ "-- What is next is asked for with a reply that this version doesn't have."
      , "arrived : Result OpError LlmArrival -> Stream {Llm} LlmError Piece"
      , "arrived (Err (OpError e)) = Failed (LlmError e)"
      , "arrived (Ok (LlmArrival pieces ending)) = foldr Next (case ending of"
      , "  LlmMore -> Wait (mapEff (mapTask arrived) (spawn llmNextOp (LlmReply \"made up\")))"
      , "  LlmFinished -> End"
      , "  LlmCutOff e -> Failed (LlmError e)) pieces"
      , "textOf : Stream {Llm} LlmError Piece -> Eff {Llm} String"
      , "textOf s = case s of"
      , "  End -> pure \"\""
      , "  Failed (LlmError e) -> pure (\", then \" <> (if e == \"not a valid stream\" then \"no stream\" else e))"
      , "  Next (Writing t) rest -> mapEff (\\more -> t <> more) (textOf rest)"
      , "  Next _ rest -> textOf rest"
      , "  Wait next -> do"
      , "    t <- next"
      , "    r <- awaitAny [t]"
      , "    case r of"
      , "      Just more -> textOf more"
      , "      Nothing -> pure \"no task\"" ]
    askFirst =
      [ "slow <- resolve res llm \"Slow\""
      , "task <- case slow of"
      , "  Ok llm -> llmCompleteTask llm [Message User \"hi\"]"
      , "  Err _ -> mapEff (mapTask (\\_ -> Err (LlmError \"no model\"))) (spawn consoleReadLineOp out)" ]
    collect prefix =
      [ "reply <- awaitAny (case taskFromWire llmCompleteOp state of"
      , "  Just t -> [t]"
      , "  Nothing -> [])"
      , "consolePrint out (\"" <> prefix <> "\" <> (case reply of"
      , "  Just (Ok text) -> text"
      , "  _ -> \"no reply\"))" ]
    shownDef =
      [ "shown : Maybe (Result LlmError String) -> String"
      , "shown (Just (Ok text)) = text"
      , "shown _ = \"no reply\"" ]
