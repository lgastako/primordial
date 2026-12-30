{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The whole compiler in the language itself (@compiler/Compile.prim@): from the text of a program to a module, or errors as text.
-- "Primordial.SelfHosted.CodegenSpec" compares many more modules.
module Primordial.SelfHosted.CompileSpec
  ( prop_selfHostedCompileMistakes
  , spec_selfHostedCompileClasses
  , spec_selfHostedCompileErrors
  , spec_selfHostedCompileItself
  , spec_selfHostedCompileMain
  , spec_selfHostedCompileModules
  , spec_selfHostedCompilePrograms
  , spec_selfHostedCompileRecords
  , spec_selfHostedCompileTypecheck
  ) where

import Primordial.Prelude

import Test.Hspec      ( Spec
                       , describe
                       , it
                       , shouldBe
                       , shouldSatisfy
                       )
import Test.QuickCheck ( Property
                       , elements
                       , forAll
                       , ioProperty
                       , vectorOf
                       , withMaxSuccess
                       )

import qualified Data.ByteString.Base64 as B64
import qualified Data.Text              as T

import Primordial.Compile             ( compileModule
                                      , compileModuleSince
                                      , compileProgramSince
                                      , parseOld
                                      )
import Primordial.SelfHosted.Compared ( agree
                                      , agreeing
                                      , codeGenerator
                                      , inParts
                                      , judged
                                      )
import Primordial.SelfHosted.Run      ( applied
                                      , examplesIn
                                      , ourRoots
                                      , preparedBase
                                      )
import Primordial.SelfHosted.Typed    ( newConstructors
                                      , spoiled
                                      )
import Primordial.Syntax              ( parseFlatModules )
import Primordial.Syntax.Files        ( Files
                                      , filesFrom
                                      )

-- | What is made of programs: modules as text, or errors. Each can have the version that it was made from after it, and one that begins with
-- @-- module@ can have any main.
compiled :: [Text] -> IO (Either Text [Text])
compiled programs = do
  base <- preparedBase
  flip inParts programs $ applied (codeGenerator <> ["Files", "Compile"])
    [ "import Bytes", "import Compile", "import Files", "import Parser", "import NewConstructors"
    , "base = " <> T.replace "Load.prepare" "Compile.prepare" base
    , "outcome : String -> String"
    , "outcome text = case (base, map pack (splitOn '\\u{1}' (unpack text))) of"
    , "  (Err e, _) -> e"
    , "  (Ok b, s :: rest) -> case (if isPrefixOf (unpack \"-- module\") (unpack s) then Compile.compileModule else Compile.compileProgram) b (files s) (since rest) s of"
    , "    Err e -> e"
    , "    Ok bytes -> Bytes.toBase64 bytes"
    , "  _ -> \"\""
    , "since rest = case rest of"
    , "  old :: _ -> (case Parser.parseModules old of"
    , "    Ok ms -> Just (NewConstructors.oldVersion ms)"
    , "    Err _ -> Nothing)"
    , "  [] -> Nothing"
      -- As if each module after the first were in a file of its own.
    , "files s = Files.filesFrom \"main.prim\" (starts 1 (splitLines s))"
    , "starts _ [] = []"
    , "starts n (l :: ls) = if n > 1 && isPrefixOf (unpack \"module \") (unpack l) then (n, pack (take 9 (unpack l)) <> \".prim\") :: starts (n + 1) ls else starts (n + 1) ls" ]
    "outcome"

expected :: Text -> Text
expected text = T.strip . either identity (cs . B64.encode) $ ((if "-- module" `T.isPrefixOf` s then compileModuleSince else compileProgramSince) old (filesOf s) s)
  where
    (s, old) = case T.splitOn "\1" text of
      s' : o : _ -> (s', rightToMaybe (parseOld "old" o))
      _          -> (text, Nothing)

filesOf :: Text -> Files
filesOf s = filesFrom "main.prim" [ (n, cs (T.take 9 l) <> ".prim") | (n, l) <- zip [1 ..] (T.lines s), n > 1, "module " `T.isPrefixOf` l ]

-- | Whether a program can be read. The messages of the two parsers are different.
isRead :: Text -> Bool
isRead text = isRight (parseFlatModules "t" (T.takeWhile (/= '\1') text))

-- | A list of errors has several, and a module is a long text.
isWrong :: Text -> Bool
isWrong = T.any (== ':')

spec_selfHostedCompileErrors :: Spec
spec_selfHostedCompileErrors = describe "the compiler in the language itself" $ do
  it "says the same of programs with new constructors, and of errors in several files" $ do
    let programs = filter (isWrong . snd) (judged expected (extra <> fst newer))
    mentions programs ["(first at ", "module Sh.prim:", "non-exhaustive patterns"]
    agree compiled programs

  it "shows errors of the parser and of what comes with the compiler like the others" $ do
    found <- applied (codeGenerator <> ["Files", "Compile"])
      [ "import Compile", "import Files"
      , "outcome : String -> String"
      , "outcome text = case map pack (splitOn '\\u{1}' (unpack text)) of"
      , "  [prelude, library, s] -> (case Compile.prepare prelude [(\"List\", library)] of"
      , "    Err e -> e"
      , "    Ok b -> case Compile.compileModule b (Files.oneFile \"main.prim\") Nothing s of"
      , "      Err e -> e"
      , "      Ok _ -> \"right\")"
      , "  _ -> \"\"" ]
      "outcome" (map (T.intercalate "\1")
        [ [small, "module List (one) where\none = 1", "import List\nmain = List.one"]
        , ["module Prelude (yes) where\nyes = no", "", ""], [small, "module List (one) where\none = 'c' + 1", "import List\nmain = 1"]
        , [small, "module List (one) where\none = two", "import List\nmain = 1"], [small, "module List (one) where\none = (\\1 -> 2) 1", "import List\nmain = 1"]
        , [small, "module List (one) where\none = (", "import List\nmain = 1"], [small, "module List (one) where\ninfix 4 +++\nx +++ y = x\none = 1 +++ 2 +++ 3", "import List\nmain = 1"]
        , [small, "", "main = \n  1 +"] ])
    map (map (T.takeWhile (/= '\n'))) found `shouldBe` Right
      [ "right", "Prelude.prim:2:7: error:", "List.prim:2:7: error:", "List.prim:2:7: error:", "List.prim:2:8: error:"
      , "List.prim:2:8: error:", "List.prim:4:15: error:", "main.prim:2:6: error:" ]
  where
    mentions programs parts = for_ parts $ \part -> (part, any ((part `T.isInfixOf`) . snd) programs) `shouldBe` (part, True)
    newer = bimap both both newConstructors
    both  = map (\(old, new) -> "-- module\n" <> new <> "\1-- module\n" <> old)
    small = "module Prelude (yes) where\nyes = 1"
    extra =
      [ "import Shapes\nmain : Resolver -> Eff r ()\nmain = Shapes.area\nmodule Shapes (area) where\narea = 1 + 'c'\n"
      , "import Shapes\nmain = 1\nmodule Shapes (area) where\narea = 1\ndata T = T\ndata T = U\n"
      , "import Shapes\nmain : Resolver -> Eff r ()\nmain _ = pure ()\nmodule Shapes (area) where\n\narea 1 = 2\n" ]

-- | The wrong programs of other specs. These are apart, so that they can run at the same time.
saysTheSameOf :: Int -> [Text] -> Spec
saysTheSameOf atLeast specs = describe "the compiler in the language itself" $
  it "says the same of wrong programs, with the file and the line" $ do
    programs <- filter (isWrong . snd) . judged expected . filter isRead . concat <$> traverse examplesIn [ "test/Primordial/" <> cs f <> "Spec.hs" | f <- specs ]
    length programs `shouldSatisfy` (> atLeast)
    agree compiled programs

spec_selfHostedCompileTypecheck, spec_selfHostedCompileRecords, spec_selfHostedCompileClasses, spec_selfHostedCompileModules :: Spec
spec_selfHostedCompileTypecheck = saysTheSameOf 20 ["Typecheck", "Typecheck/Exhaustive"]
spec_selfHostedCompileRecords   = saysTheSameOf 10 ["Records"]
spec_selfHostedCompileClasses   = saysTheSameOf 20 ["Classes"]
spec_selfHostedCompileModules   = saysTheSameOf 10 ["Modules"]

spec_selfHostedCompileMain :: Spec
spec_selfHostedCompileMain = describe "the compiler in the language itself" $
  it "accepts the same types for main and resume" $ do
    let results = judged expected (map T.unlines programs)
        (right, wrong) = splitAt 10 results
    [ p | p <- right, isWrong (snd p) ] `shouldBe` []
    [ p | p <- wrong, not (isWrong (snd p)) ] `shouldBe` []
    agree compiled results
  where
    programs =
      [ ["main : Resolver -> Eff r ()", "main _ = pure ()"], ["main _ = same 1 (pure ())", "same : a -> Eff r b -> Eff r b", "same _ x = x"], ["main : Resolver -> Eff {Console, Llm} ()", "main = main"]
      , ["main : a -> b", "main = main", "resume : a -> b -> c", "resume = resume"], ["main : Resolver -> Eff {Console | r} ()", "main _ = pure ()", "resume : Resolver -> Wire -> Eff {Tui} ()", "resume _ _ = pure ()"]
      , ["main : Monad m => Resolver -> m ()", "main _ = pure ()"], ["type Go = Resolver -> Eff {Self} ()", "main : Go", "main _ = pure ()"], ["main : a -> Eff r b", "main = main"]
      , ["module Demo () where", "main : Resolver -> Eff r ()", "main _ = pure ()"]
      , ["class Monad m => Host m where", "  none : m ()", "instance Host (Eff r) where", "  none = pure ()", "main : Host m => Resolver -> m ()", "main _ = none"]
        -- Wrong ones
      , ["main = 1"], ["f = 1"], ["module Demo () where", "import Other", "f = 1", "module Other (main) where", "main : Resolver -> Eff r ()", "main _ = pure ()"], ["main : Resolver -> Eff r Int", "main _ = pure 1"]
      , ["main : Resolver -> Maybe ()", "main _ = Nothing"], ["main : Resolver -> Eff r ()", "main _ = pure ()", "resume = 1"], ["main : Resolver -> Eff r ()", "main _ = pure ()", "resume : Resolver -> Eff r ()", "resume = main"]
      , ["main : Show a => a -> b", "main = main"], ["main : Show a => Resolver -> Eff r ()", "main _ = pure ()"], ["main : Handle Console -> Eff {Console} ()", "main _ = pure ()"], ["main = 1", "resume = 2"]
      , ["import Prelude hiding (Resolver)", "data Resolver = R", "main : Resolver -> Eff r ()", "main _ = pure ()"], ["main : Resolver -> Eff r ()", "main _ = pure ()", "resume : Wire -> Resolver -> Eff r ()", "resume _ _ = pure ()"] ]

spec_selfHostedCompilePrograms :: Spec
spec_selfHostedCompilePrograms = describe "the compiler in the language itself" $
  it "compiles the chat bot and our other programs for the host" $ do
    programs <- filter (not . isWrong . snd) . judged expected <$> ourRoots
    length programs `shouldSatisfy` (> 3)
    agree compiled programs

-- | Our own programs with a mistake in them.
prop_selfHostedCompileMistakes :: Property
prop_selfHostedCompileMistakes = withMaxSuccess 1 . ioProperty $ ourRoots <&> \roots ->
  forAll (vectorOf 32 (elements (map code roots) >>= spoiled 0)) $ \spoilt ->
    let programs = filter isRead spoilt in agreeing (compiled programs) programs (map expected programs)
  where
    code = T.unlines . filter (not . T.isPrefixOf "--" . T.stripStart) . T.lines

spec_selfHostedCompileItself :: Spec
spec_selfHostedCompileItself = describe "the compiler in the language itself" $
  it "compiles itself to the module that the Haskell compiler makes of it, in the stack of a browser" $ do
    itself <- filter ("module Compile (" `T.isInfixOf`) <$> ourRoots
    length itself `shouldBe` 1
    found <- compiled (map ("-- module\n" <>) itself)
    let wanted = traverse (map (cs . B64.encode) . compileModule "main.prim" . ("-- module\n" <>)) itself
    -- They are far too long to be shown.
    map (map T.length) found `shouldBe` map (map T.length) wanted
    (found == wanted) `shouldBe` True
