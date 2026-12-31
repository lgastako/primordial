{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The compiler that is written in the language itself, for tests. It has no effects, so these are functions, although
-- another process computes them (@host/test/compiler/answer.mjs@), which is started for the first one and then kept.
module Primordial.Own
  ( Compiler(..)
  , Prelude'(..)
  , Request(..)
  , Types
  , checkFiles
  , checkProgram
  , checkProgramSince
  , checkWith
  , compileModule
  , compileModuleWith
  , compileProgram
  , compileProgramWith
  , errorsIn
  , errorsOf
  , joinedText
  , syntaxWith
  , treeWith
  , typesBy
  , typesFrom
  , valueBy
  ) where

import Primordial.Prelude

import System.IO        ( hFlush
                        , hSetBinaryMode
                        )
import System.IO.Unsafe ( unsafePerformIO )
import System.Process   ( CreateProcess(..)
                        , StdStream(..)
                        , createProcess
                        , proc
                        )

import qualified Data.ByteString       as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.Char             as C
import qualified Data.Text             as T
import qualified Numeric               as N

-- | The one that this source has, or the seed (@seed/@), an older one, with the prelude that it came with.
data Compiler = Current | Seed

-- | The prelude that a program gets.
data Prelude'
  = Usual
  | Open    -- ^ with nothing in it that is private, to test the prelude itself and the host. No program can have that.
  | None    -- ^ an empty one, so there is only what is built in

data Request = Request
  { prelude :: Prelude'
  , wanted  :: Text                          -- ^ program, module, types, syntax, tree, text or value
  , file    :: FilePath
  , source  :: Text
  , files   :: [(Text, (FilePath, Text))]    -- ^ those of other modules, by name
  , base    :: Maybe Text                    -- ^ the version that it was made from
  }

-- | The definitions of a program with their types.
type Types = [(Text, Text)]

compileModule, compileProgram :: FilePath -> Text -> Either Text ByteString
compileModule  = compileModuleWith Usual
compileProgram = compileProgramWith Usual

compileModuleWith, compileProgramWith :: Prelude' -> FilePath -> Text -> Either Text ByteString
compileModuleWith with path src  = answer (Request with "module" path src [] Nothing)
compileProgramWith with path src = answer (Request with "program" path src [] Nothing)

checkProgram :: FilePath -> Text -> Either Text Types
checkProgram = checkWith Usual

checkWith :: Prelude' -> FilePath -> Text -> Either Text Types
checkWith with path src = typesOf (Request with "types" path src [] Nothing)

-- | Given the version that a program was made from.
checkProgramSince :: Text -> FilePath -> Text -> Either Text Types
checkProgramSince old path src = typesOf (Request Usual "types" path src [] (Just old))

-- | Given the files of other modules, too.
checkFiles :: [(Text, (FilePath, Text))] -> FilePath -> Text -> Either Text Types
checkFiles others path src = typesOf (Request Usual "types" path src others Nothing)

-- | The program with all parentheses that it could have, and its syntax tree. Its names aren't resolved.
syntaxWith, treeWith :: Prelude' -> FilePath -> Text -> Either Text Text
syntaxWith with path src = decodeUtf8 <$> answer (Request with "syntax" path src [] Nothing)
treeWith with path src   = decodeUtf8 <$> answer (Request with "tree" path src [] Nothing)

-- | The text of all files of a program, given those of other modules, too.
joinedText :: [(Text, (FilePath, Text))] -> FilePath -> Text -> Either Text Text
joinedText others path src = decodeUtf8 <$> answer (Request None "text" path src others Nothing)

typesBy :: Compiler -> FilePath -> Text -> Either Text Types
typesBy which path src = typesFrom which (Request Usual "types" path src [] Nothing)

-- | What the @main@ of a program is, or the runtime error.
valueBy :: Compiler -> FilePath -> Text -> Either Text Text
valueBy which path src = decodeUtf8 <$> answerOf which (Request Usual "value" path src [] Nothing)

typesOf :: Request -> Either Text Types
typesOf = typesFrom Current

typesFrom :: Compiler -> Request -> Either Text Types
typesFrom which request = map (map (second (T.drop 3) . T.breakOn " : ") . filter (not . T.null) . T.lines . decodeUtf8) (answerOf which request)

-- | Each of the errors in a file.
errorsOf :: FilePath -> Text -> [Text]
errorsOf path = map (T.strip . ((cs path <> ":") <>)) . drop 1 . T.splitOn ("\n" <> cs path <> ":") . ("\n" <>)

-- | Only their messages, without the places.
errorsIn :: FilePath -> Text -> [Text]
errorsIn path = map (T.replace "\n  " "\n" . T.strip . T.drop (T.length ": error:") . snd . T.breakOn ": error:") . errorsOf path

answer :: Request -> Either Text ByteString
answer = answerOf Current

answerOf :: Compiler -> Request -> Either Text ByteString
answerOf which request = unsafePerformIO $ do
  -- Its source can be an answer, too (joinedText), so it has to be complete before this waits for its turn.
  line <- evaluate (encodeUtf8 (json request) <> "\n")
  withMVar (case which of { Current -> running; Seed -> runningSeed }) (asked line)

asked :: ByteString -> (Handle, Handle) -> IO (Either Text ByteString)
asked request (toIt, fromIt) = do
  BS.hPut toIt request
  hFlush toIt
  line <- decodeUtf8 <$> B8.hGetLine fromIt
  case T.words line of
    [kind, size] | Just n <- readMaybe (T.unpack size) -> BS.hGet fromIt n <&> \bytes -> case kind of
      "errors" -> Left (decodeUtf8 bytes)
      "failed" -> Left ("the compiler failed: " <> decodeUtf8 bytes)
      _        -> Right bytes
    _ -> panic ("not an answer: " <> line)
{-# NOINLINE answerOf #-}

-- | It ends when this process does, because then its input ends.
running, runningSeed :: MVar (Handle, Handle)
running     = unsafePerformIO (started "made")
runningSeed = unsafePerformIO (started "seed")
{-# NOINLINE running #-}
{-# NOINLINE runningSeed #-}

started :: FilePath -> IO (MVar (Handle, Handle))
started dir =
  createProcess (proc "node" ["host/test/compiler/answer.mjs", dir]) { std_in = CreatePipe, std_out = CreatePipe } >>= \case
    (Just toIt, Just fromIt, _, _) -> do
      for_ [toIt, fromIt] (`hSetBinaryMode` True)
      ready <- B8.hGetLine fromIt
      when (ready /= "ready") (panic ("the compiler could not be started: " <> decodeUtf8 ready))
      newMVar (toIt, fromIt)
    _ -> panic "no pipes"

json :: Request -> Text
json r = object $
  [ ("prelude", string (case prelude r of { Usual -> "usual"; Open -> "open"; None -> "none" })), ("wanted", string (wanted r))
  , ("file", string (cs (file r))), ("source", string (source r)), ("base", maybe "null" string (base r))
  , ("files", object [ (n, "[" <> string (cs path) <> "," <> string text <> "]") | (n, (path, text)) <- files r ]) ]
  where
    object fields = "{" <> T.intercalate "," [ string n <> ":" <> v | (n, v) <- fields ] <> "}"
    string s = "\"" <> T.concatMap escaped s <> "\""
    escaped c
      | c == '"' || c == '\\' = T.pack ['\\', c]
      | C.isControl c         = "\\u" <> T.justifyRight 4 '0' (cs (N.showHex (C.ord c) ""))
      | otherwise             = T.singleton c
