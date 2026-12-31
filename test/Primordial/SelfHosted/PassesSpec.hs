{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Single passes of the compiler, as functions: what they say of things that no program shows as well, and that long programs don't need a
-- deep stack ('applied' runs them with the one of a browser).
module Primordial.SelfHosted.PassesSpec
  ( prop_printed
  , spec_compile
  , spec_deps
  , spec_joining
  , spec_lexer
  , spec_libraries
  , spec_long
  , spec_parserPlaces
  , spec_printer
  ) where

import Primordial.Prelude

import Test.Hspec      ( Expectation
                       , Spec
                       , describe
                       , it
                       , shouldBe
                       , shouldSatisfy
                       )
import Test.QuickCheck ( Property
                       , conjoin
                       , counterexample
                       , elements
                       , forAllBlind
                       , tabulate
                       , vectorOf
                       , withMaxSuccess
                       , (===)
                       )

import qualified Data.ByteString.Base64 as B64
import qualified Data.Text              as T

import Primordial.Own                 ( Prelude'(..)
                                      , compileModule
                                      , compileProgram
                                      , syntaxWith
                                      )
import Primordial.SelfHosted.Programs ( genKinds
                                      , genNames
                                      , genOperators
                                      )
import Primordial.SelfHosted.Run      ( allSources
                                      , applied
                                      , codeGenerator
                                      , frontEnd
                                      , ourRoots
                                      , preparedBase
                                      , typeChecker
                                      )
import Primordial.SelfHosted.Typed    ( classBasis
                                      , genRunnable
                                      , genTyped
                                      )
import Primordial.Syntax.Helpers      ( treeAs )

-- * Lexer and parser

-- | What the lexer in the language makes of each source, one token on each line.
lexed :: [Text] -> IO (Either Text [Text])
lexed = applied ["Lexer", "ShowTokens"] ["import Lexer (lex)", "import ShowTokens (showTokens)"]
  "\\s -> showTokens (lex s)"

spec_lexer :: Spec
spec_lexer = describe "the lexer" $ do
  it "says what is wrong and where, as the last token" $ do
    let cases =
          [ ("x = \"ab\ny", "1:5 1:5 wrong this string has no end on its line")
          , ("x = \"a\\q\"", "1:7 1:7 wrong unknown escape; there are \\n \\t \\r \\0 \\\\ \\\" \\' and \\u{...}")
          , ("'\\u{D800}'", "1:2 1:2 wrong \\u{...} is not a Unicode scalar value")
          , ("'\\u{}'", "1:2 1:2 wrong \\u{...} is not a Unicode scalar value")
          , ("'\\u{ffffffffffffffffffff}'", "1:2 1:2 wrong \\u{...} is not a Unicode scalar value")
          , ("'\\u12'", "1:2 1:2 wrong unknown escape; there are \\n \\t \\r \\0 \\\\ \\\" \\' and \\u{...}")
          , ("'\\u{12'", "1:2 1:2 wrong this should be \\u{...}, with a hexadecimal number")
          , ("''", "1:1 1:1 wrong there is no character between these quotes")
          , ("'ab'", "1:1 1:1 wrong a quote has to follow after one character; strings are in double quotes")
          , ("x\n {- {- -}", "2:2 2:2 wrong this comment has no end")
          , ("12ab", "1:1 1:1 wrong this is neither a number nor a name")
          , ("0x", "1:1 1:1 wrong this is neither a number nor a name")
          , ("9223372036854775809", tooLarge), ("99999999999999999999", tooLarge)
          , ("0x8000000000000001", tooLarge), ("0x18000000000000000", tooLarge)
          , ("gr\246\223e", "1:3 1:3 wrong only ASCII characters can be used here; others can be in strings, characters and comments")
          , ("x\160", "1:2 1:2 wrong only ASCII characters can be used here; others can be in strings, characters and comments")
          , ("a;b", "1:2 1:2 wrong unexpected character ';'")
          , ("A.B.+", "1:4 1:4 wrong the name of a module is a single word") ]
    found <- lexed (map fst cases)
    map (map (lastMay . T.lines)) found `shouldBe` Right (map (Just . snd) cases)

  it "reads the number that is only allowed after a minus sign" $
    lexed ["-9223372036854775808 0x8000000000000000"] >>= (`shouldBe` Right
      ["1:1 1:2 operator -\n1:2 1:21 number -9223372036854775808\n1:22 1:40 number -9223372036854775808"])

  it "copes with long input in the stack of a browser" $ do
    found <- lexed [T.replicate 20000 "ab ", "x" <> T.replicate 20000 "a", T.replicate 20000 " " <> "a", "{-" <> T.replicate 20000 "\n" <> "-}a"]
    map (map (lastMay . T.lines)) found `shouldBe` Right
      [ Just "1:59998 1:60000 variable ab", Just ("1:1 1:20002 variable x" <> T.replicate 20000 "a")
      , Just "1:20001 1:20002 variable a", Just "20001:3 20001:4 variable a" ]
  where
    tooLarge = "1:1 1:1 wrong this number is too large for an Int, which goes up to 9223372036854775807"

-- | What the parser in the language makes of each source: a tree or an error, each after a word.
parsed :: [Text] -> IO (Either Text [Text])
parsed = applied ["Lexer", "Syntax", "Parser"]
  [ "import Lexer (Place(..))", "import Parser (ParseError(..), parseModules)"
  , "outcome : String -> String"
  , "outcome s = case parseModules s of"
  , "  Ok ms -> \"tree \" <> show ms"
  , "  Err (ParseError (Place l k) message) -> \"error \" <> showInt l <> \":\" <> showInt k <> \" \" <> message" ]
  "outcome"

spec_parserPlaces :: Spec
spec_parserPlaces = describe "the parser" $ do
  it "says what is wrong and where" $ do
    let cases =
          [ ("f x = \n", "1:6 expected an expression, but the text ends here")
          , ("f x = (1, 2\ng = 3\n", "2:1 expected ')', but 'g' is not indented enough to belong to this")
          , ("x = do\n  y <- z\n", "2:9 the last statement of a do block has to be an expression")
          , ("data t = A\n", "1:6 expected a name that begins with a capital letter, but found 't'")
          , ("module A where\n", "1:10 a module has to say what it exports: module A (...) where")
          , ("module A.B () where\n", "1:8 the name of a module is a single word")
          , ("x = 1\n  module A () where\n", "2:3 the header of a module has to begin at the left margin")
          , ("infixl 10 +\n", "1:8 the precedence of an operator is between 0 and 9")
          , ("x = 1 2 =\n", "1:9 unexpected '='")
          , ("x = \"ab\n", "1:5 this string has no end on its line")
          , ("f 1 + = 2\n", "1:5 expected '=', but found '+'")
          , ("x = let y = 1\nz = 2\n", "2:1 expected 'in', but 'z' is not indented enough to belong to this") ]
    found <- parsed (map fst cases)
    found `shouldBe` Right (map (("error " <>) . snd) cases)

  it "copes with long and nested input in the stack of a browser" $ do
    let sources =
          -- Applications are nested in the tree, and showing that takes stack, too.
          [ T.replicate 5000 "f 1 = 1\n", "x = f" <> T.replicate 300 " 1", "x = 1" <> T.replicate 5000 " + 1"
          , "x = [1" <> T.replicate 5000 ", 1" <> "]", "x = do\n" <> T.replicate 5000 "  y\n"
          , "x = " <> T.replicate 150 "(" <> "1" <> T.replicate 150 ")" ]
    found <- parsed sources
    map (map (T.take 5)) found `shouldBe` Right (map (const "tree ") sources)

-- * Printer

-- | What is printed is parsed as the same tree.
sameTree :: Text -> Expectation
sameTree src = printedTree src `shouldBe` treeAs src

printedTree :: Text -> Either Text Text
printedTree src = syntaxWith None "t" src >>= treeAs

prop_printed :: Property
prop_printed = withMaxSuccess 1 . forAllBlind (vectorOf 200 program) $ \programs ->
  tabulate "parsed" (map (show . isRight . treeAs) programs) $ conjoin
    [ counterexample (cs p) (printedTree p === treeAs p) | p <- programs ]
  where
    program = join (elements [genOperators, genNames, genKinds, genRunnable, genTyped True])

spec_printer :: Spec
spec_printer = describe "the printer" $
  it "prints our sources so that the same tree is parsed" $
    allSources >>= traverse_ sameTree

-- * Files and dependencies

-- | The joined text, and where each of its lines comes from; or what is wrong. After a @!@ comes each module that was looked for.
joined :: [Text] -> IO (Either Text [Text])
joined = applied (codeGenerator <> ["Files", "Compile", "Join"])
  [ "import Files", "import Join", "import Lexer", "import Syntax"
  , "outcome : String -> String"
  , "outcome text = case map pack (splitOn '\\u{1}' (unpack text)) of"
  , "  own :: others -> go others \"\" (Join.joinProgram \"d/p.prim\" own)"
  , "  _ -> \"\""
  , "go others asked search = case search of"
  , "  Join.NotJoined e -> asked <> e"
  , "  Join.Look n found -> go others (asked <> \"!\" <> n) (found (file n others))"
  , "  Join.Found j -> asked <> j.text <> concatStrings (map (\\l -> Files.renderError j.files (Syntax.Span (Lexer.Place l 1) (Lexer.Place l 1)) \"\") (upTo 1 (length (splitLines j.text))))"
  , "file n others = case others of"
  , "  m :: text :: rest -> if m == n then Just (\"d/\" <> n <> \".prim\", text) else file n rest"
  , "  _ -> Nothing"
  , "upTo : Int -> Int -> [Int]"
  , "upTo a b = if a > b then [] else a :: upTo (a + 1) b" ]
  "outcome"

spec_joining :: Spec
spec_joining = describe "joining files" $ do
  it "asks for each module once, and knows where the lines are from" $ do
    found <- joined (map (T.intercalate "\1")
      [ ["x = 1"], ["import A\nimport Map\nx = 1\n", "A", "module A () where\nimport B\nimport A", "B", "module B () where"] ])
    map (map (T.replace "\n" "|" . T.replace ": error:\n  \n" " ")) found `shouldBe` Right
      [ "x = 1d/p.prim:1:1: error:"
      , "!Map!A!Bimport A|import Map|x = 1||module A () where|import B|import A||module B () where"
        <> "d/p.prim:1:1 d/p.prim:2:1 d/p.prim:3:1 d/p.prim:4:1 d/A.prim:1:1 d/A.prim:2:1 d/A.prim:3:1 d/A.prim:4:1 d/B.prim:1:1: error:" ]
  it "names the file that can't be read" $ do
    found <- joined (map (T.intercalate "\1") [ ["import A\nx = = 1"], ["import A\n", "A", "module A () where\nx = ("] ])
    map (map (T.intercalate ":" . take 2 . T.splitOn ":")) found `shouldBe` Right [ "d/p.prim:2", "!Ad/A.prim:2" ]

spec_deps :: Spec
spec_deps = describe "the order of definitions" $ do
  it "finds circles, also of a single node" $ do
    found <- applied ["Lexer", "Syntax", "Deps"] ["import Deps (components)"]
      "\\_ -> show (components [('a', 1, [2]), ('b', 2, [3]), ('c', 3, [2]), ('d', 4, [4, 1]), ('e', 5, [9])])" [""]
    found `shouldBe` Right ["[(['e'], False), (['b', 'c'], True), (['a'], False), (['d'], True)]"]

  it "copes with a long chain and a large circle in the stack of a browser" $ do
    found <- applied ["Lexer", "Syntax", "Deps"]
      [ "import Deps (components)", "upTo : Int -> [Int] -> [Int]", "upTo n xs = if n == 0 then xs else upTo (n - 1) (n :: xs)"
      , "sizes : Int -> [(Int, Bool)]"
      , "sizes end = map (\\(xs, circle) -> (length xs, circle)) (components (map (\\n -> (n, n, [if n == 10000 then end else n + 1])) (upTo 10000 [])))" ]
      "\\_ -> show (length (sizes 0), any (\\(_, circle) -> circle) (sizes 0), sizes 1)" [""]
    found `shouldBe` Right ["(10000, False, [(10000, True)])"]

-- * What comes with the compiler

spec_libraries :: Spec
spec_libraries = describe "what comes with the compiler" $ do
  it "has a signature for each definition" $ do
    -- With one missing, the order in which definitions are inferred could depend on it, and with that the errors in a program.
    names   <- filter (not . T.null) . T.lines <$> readFile "prelude/names"
    sources <- for names $ \n -> readFile (cs ("prelude/" <> n <> ".prim"))
    found   <- applied ["Lexer", "Syntax", "Parser"]
      [ "import Parser (parseModules)", "import Set", "import Syntax (Module(..), Decl(..), unName)"
      , "outcome : String -> String"
      , "outcome s = case parseModules s of"
      , "  Err _ -> \"not parsed\""
      , "  Ok ms -> let"
      , "    ds = concatMap (\\(Module _ _ ds) -> ds) ms"
      , "    signed = Set.fromList (concatMap (\\d -> case d of"
      , "      DSig _ ns _ -> ns"
      , "      _ -> []) ds)"
      , "    in intercalate \" \" (concatMap (\\d -> case d of"
      , "      DFun _ n _ -> if Set.member n signed then [] else [unName n]"
      , "      _ -> []) ds)" ]
      "outcome" sources
    found `shouldBe` Right (map (const "") sources)
  it "is reported if its names are wrong" $ do
    found <- applied frontEnd
      [ "import Load", "import Errors (ScopeError(..))", "import Syntax (Module)"
      , "base = Load.prepare \"module Prelude (f) where\\nf = 1\" [(\"L\", \"module L (g) where\\nimport K\\n\"), (\"M\", \"module M (\"), (\"N\", \"module N (h) where\\nh = nope\\nf = 1\\nh = 2\")]"
      , "outcome s = case base of"
      , "  Err _ -> \"no prelude\""
      , "  Ok b -> case Load.load b s of"
      , "    Err (Load.NotRight n es) -> n <> \": \" <> intercalate \"; \" (map message es)"
      , "    Err (Load.NotParsed (Just n) _) -> n"
      , "    Err _ -> \"something else\""
      , "    Ok _ -> \"right\""
      , "message e = case e of"
      , "  ScopeError _ m -> m"
      , "  Repeated _ m _ -> m" ]
      "outcome" ["main = f", "import L\nmain = f", "import M\nmain = f", "import N\nmain = f"]
    found `shouldBe` Right
      [ "right"
      , "L: this module doesn't define 'g', so it can't export it; there is no module 'K' (it would be in the file K.prim, next to the program)"
      , "M"
      , "N: variable not in scope: 'nope'; multiple definitions of 'h'" ]
  it "says if something is wrong with what comes with the compiler, whatever is wrong with the program" $ do
    found <- applied typeChecker
      [ "import Check (Wrong(..))", "import Load"
      , "outcome : String -> String"
      , "outcome library = case Check.prepare \"module Prelude (yes) where\\nyes = 1\" [(\"List\", library)] of"
      , "  Err e -> show e"
      , "  Ok b -> case Check.check b Nothing \"import List\\nmain = 'c' + 1\" of"
      , "    Ok _ -> \"right\""
      , "    Err (NotTyped m es) -> \"wrong \" <> show (m, length es)"
      , "    Err (NotExhaustive m es) -> \"partial \" <> show (m, length es)"
      , "    Err e -> show e" ]
      "outcome"
      [ "module List (one) where\none = 1 + " <> x | x <- ["1", "'c'", "(\\1 -> 2) 1"] ]
    found `shouldBe` Right [ "wrong (Nothing, 1)", "wrong (Just \"List\", 1)", "partial (Just \"List\", 1)" ]
  it "knows the constructors of everything that a module imports" $ do
    found <- applied typeChecker
      [ "import Check (Wrong(..))", "import Exhaustive (ExhaustiveError(..))"
      , "outcome : String -> String"
      , "outcome text = case map pack (splitOn '\\u{1}' (unpack text)) of"
      , "  [one, two, program] -> (case Check.prepare \"module Prelude (M(..)) where\\ndata M = N | J M\" [(\"List\", \"module List (L(..)) where\\ndata L = A | B\\n\" <> one), (\"Map\", \"module Map (two) where\\nimport List\\n\" <> two)] of"
      , "    Err e -> show e"
      , "    Ok b -> case Check.check b Nothing (\"import List\\nimport Map\\n\" <> program) of"
      , "      Ok _ -> \"right\""
      , "      Err (NotExhaustive m es) -> \"partial \" <> show (m, map (\\(ExhaustiveError _ message) -> message) es)"
      , "      Err e -> show e)"
      , "  _ -> \"\"" ]
      "outcome" (map (T.intercalate "\1")
        [ [ "", "two N = 1\ntwo (J _) = 2", "f List.A = 1\nf List.B = 2\ng N = 1\ng (J _) = 2" ]
        , [ "one (J _) = 1", "two = 1", "" ], [ "", "two (J _) = 1", "" ], [ "", "two List.A = 1", "" ], [ "", "two = 1", "f List.B = 1" ], [ "", "two = 1", "f N = 1" ] ])
    let missing m f p = "partial (" <> m <> ", [\"non-exhaustive patterns in '" <> f <> "': not matched: " <> p <> "\"])"
    found `shouldBe` Right
      [ "right", missing "Just \"List\"" "one" "N", missing "Just \"Map\"" "two" "N", missing "Just \"Map\"" "two" "B"
      , missing "Nothing" "f" "A", missing "Nothing" "f" "J _" ]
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
    small = "module Prelude (yes) where\nyes = 1"

-- * Whole programs

spec_compile :: Spec
spec_compile = describe "the compiler" $ do
  it "accepts these types for main and resume" $
    for_ (map T.unlines right) $ \p -> (p, void (compileProgram "main.prim" p)) `shouldBe` (p, Right ())
  it "rejects others, and says so" $
    for_ (map T.unlines wrong) $ \p -> (p, compileProgram "main.prim" p) `shouldSatisfy` either (T.isInfixOf "main.prim:") (const False) . snd
  it "compiles itself in the stack of a browser, to the same as in a larger one" $ do
    itself <- filter ("module Compile (" `T.isInfixOf`) <$> ourRoots
    length itself `shouldBe` 1
    base  <- preparedBase
    found <- applied (codeGenerator <> ["Files", "Compile"])
      [ "import Bytes", "import Compile", "import Files"
      , "base = " <> T.replace "Load.prepare" "Compile.prepare" base
      , "outcome : String -> String"
      , "outcome s = case base of"
      , "  Err e -> e"
      , "  Ok b -> case Compile.compileModule b (Files.oneFile \"main.prim\") Nothing s of"
      , "    Err e -> e"
      , "    Ok bytes -> Bytes.toBase64 bytes" ]
      "outcome" itself
    let wanted = traverse (map (cs . B64.encode) . compileModule "main.prim") itself
    -- They are far too long to be shown.
    map (map T.length) found `shouldBe` map (map T.length) wanted
    (found == wanted) `shouldBe` True
  where
    right =
      [ ["main : Resolver -> Eff r ()", "main _ = pure ()"], ["main _ = same 1 (pure ())", "same : a -> Eff r b -> Eff r b", "same _ x = x"], ["main : Resolver -> Eff {Console, Llm} ()", "main = main"]
      , ["main : a -> b", "main = main", "resume : a -> b -> c", "resume = resume"], ["main : Resolver -> Eff {Console | r} ()", "main _ = pure ()", "resume : Resolver -> Wire -> Eff {Tui} ()", "resume _ _ = pure ()"]
      , ["main : Monad m => Resolver -> m ()", "main _ = pure ()"], ["type Go = Resolver -> Eff {Self} ()", "main : Go", "main _ = pure ()"], ["main : a -> Eff r b", "main = main"]
      , ["module Demo () where", "main : Resolver -> Eff r ()", "main _ = pure ()"]
      , ["class Monad m => Host m where", "  none : m ()", "instance Host (Eff r) where", "  none = pure ()", "main : Host m => Resolver -> m ()", "main _ = none"] ]
    wrong =
      [ ["main = 1"], ["f = 1"], ["module Demo () where", "import Other", "f = 1", "module Other (main) where", "main : Resolver -> Eff r ()", "main _ = pure ()"], ["main : Resolver -> Eff r Int", "main _ = pure 1"]
      , ["main : Resolver -> Maybe ()", "main _ = Nothing"], ["main : Resolver -> Eff r ()", "main _ = pure ()", "resume = 1"], ["main : Resolver -> Eff r ()", "main _ = pure ()", "resume : Resolver -> Eff r ()", "resume = main"]
      , ["main : Show a => a -> b", "main = main"], ["main : Show a => Resolver -> Eff r ()", "main _ = pure ()"], ["main : Handle Console -> Eff {Console} ()", "main _ = pure ()"], ["main = 1", "resume = 2"]
      , ["import Prelude hiding (Resolver)", "data Resolver = R", "main : Resolver -> Eff r ()", "main _ = pure ()"], ["main : Resolver -> Eff r ()", "main _ = pure ()", "resume : Wire -> Resolver -> Eff r ()", "resume _ _ = pure ()"] ]

-- * Long programs

-- | Programs in which much follows something else, or is inside of it.
longPrograms :: [Text]
longPrograms =
  [ classBasis <> T.unlines ([ "a = do" ] <> statements "  " <> [ "b n = c 1", "  where", "    c k = do" ] <> statements "      ")
  , classBasis <> T.unlines ([ "a = [" <> T.intercalate ", " (times (\i -> show i)) <> "]" ]
      <> [ "b x" ] <> times (\i -> "  | x == " <> show i <> " = 'c'") <> [ "  | otherwise = 'd'" ]
      <> times (\i -> "c " <> show i <> " = " <> show i) <> [ "c _ = 0" ]
      <> [ "d x = case x of" ] <> times (\i -> "  " <> show i <> " -> " <> show i) <> [ "  _ -> 0" ]
      <> [ "e = let" ] <> times (\i -> "    a" <> show i <> " = " <> (if i == 1 then "1" else "a" <> show (i - 1))) <> [ "  in a1000" ]
      <> [ "f = let" ] <> times (\i -> "    a" <> show i <> " = a" <> show (i `mod` 1000 + 1)) <> [ "  in a1000" ]
      <> times (\i -> "g" <> show i <> " x = " <> (if i == 1 then "x" else "g" <> show (i - 1) <> " (x + 1)")) ) ]
  where
    times :: (Int -> Text) -> [Text]
    times f = map f [1 .. 1000]
    statements :: Text -> [Text]
    statements s = times (\i -> s <> (if even i then "say " <> show i else "x" <> show i <> " <- query \"\"")) <> [ s <> "pure x999" ]

-- | In which every line has an error, or something is there often.
spec_long :: Spec
spec_long = describe "long programs" $ do
  it "are compiled in the stack of a browser" $ do
    found <- compiledLong ([names, long, block, classy] <> longPrograms)
    found `shouldBe` Right (replicate 6 "right")
  it "can have an error in every line" $ do
    found <- compiledLong [mistakes, repeated, wrongTypes]
    found `shouldBe` Right ["2000 errors: main.prim:1:6: error:", "8998 errors: main.prim:1:1: error:", "2000 errors: main.prim:1:6: error:"]
  where
    times n f = map f [1 .. n :: Int]
    names = T.unlines $
      [ "import A (" <> T.intercalate ", " (times 1000 (\i -> "g" <> show i)) <> ")", "main = [" <> T.intercalate ", " (times 3000 (\i -> "f" <> show (i `mod` 1000 + 1))) <> "]" ]
      <> times 1000 (\i -> "f" <> show i <> " x = x + g" <> show i)
      <> [ "module A (" <> T.intercalate ", " (times 1000 (\i -> "g" <> show i)) <> ") where" ] <> times 1000 (\i -> "g" <> show i <> " = 1")
    -- Every line has another error.
    mistakes = T.unlines (times 2000 (\i -> "f" <> show i <> " = Prelude.g" <> show i))
    repeated = T.unlines $
      times 1000 (\i -> "g" <> show i <> " : Int") <> times 1000 (const "f = 1\ng = 2") <> times 1000 (\i -> "type T" <> show i <> " = T" <> show (i + 1))
      <> [ "type T1001 = T1", "h " <> T.unwords (times 1000 (const "a")) <> " = [" <> T.intercalate ", " (times 2000 (\i -> "x" <> show i)) <> "]" ]
      <> [ "k = do" ] <> times 1000 (\i -> "  let y = " <> show i) <> times 1000 (const "  y <- pure 1") <> [ "  z" ]
      <> times 1000 (\i -> "l " <> show i <> " = " <> show i) <> [ "l = 1" ]
      <> [ "data D = " <> T.intercalate " | " (times 1000 (const "C")), "class C a where" ] <> times 1000 (const "  m : a")
    long = T.unlines $
      times 1000 (\i -> "f" <> show i <> " x = " <> (if i == 1 then "x" else "f" <> show (i - 1) <> " (x + 1)"))
      <> [ "g : Int -> Int" ] <> times 1000 (\i -> "g " <> show i <> " = f" <> show i <> " " <> show i) <> [ "g _ = 0" ]
      <> [ "h x = case x of" ] <> times 1000 (\i -> "  " <> show i <> " -> " <> show i) <> [ "  _ -> 0" ]
      <> [ "k = let" ] <> times 1000 (\i -> "    a" <> show i <> " = " <> (if i == 1 then "1" else "a" <> show (i - 1))) <> [ "  in [" <> T.intercalate ", " (times 1000 (\i -> "a" <> show i)) <> "]" ]
      <> [ "l x" ] <> times 1000 (\i -> "  | x == " <> show i <> " = 'c'") <> [ "  | otherwise = 'd'" ]
      -- All of these refer to each other.
      <> times 1000 (\i -> "m" <> show i <> " x = m" <> show (i `mod` 1000 + 1) <> " x")
      <> times 1000 (\i -> "data T" <> show i <> " a = C" <> show i <> " a (T" <> show (i `mod` 1000 + 1) <> " a)")
    wrongTypes = T.unlines (times 1000 (\i -> "f" <> show i <> " = 'c' + " <> show i) <> times 1000 (\i -> "g" <> show i <> " : D" <> " Int -> Int\ng" <> show i <> " = 1") <> ["data D = D"])
    -- A block becomes something deep.
    block  = classBasis <> T.unlines ([ "a = do" ] <> times 1000 (\i -> if even i then "  say " <> show i else "  x" <> show i <> " <- query \"\"") <> [ "  pure x999" ])
    classy = classBasis <> T.unlines (
      [ "data Big = " <> T.intercalate " | " (times 300 (\i -> "B" <> show i <> (if even i then " Int" else ""))) <> " deriving (Eq, Ord, Show)" ]
      <> times 500 (\i -> "data S" <> show i <> " = S" <> show i <> "\ninstance Show S" <> show i <> " where\n  show _ = \"\"")
      <> times 500 (\i -> "c" <> show i <> " x = " <> (if i == 1 then "show x" else "c" <> show (i - 1) <> " x <> show (x == x)")) )

-- | Whether these can be compiled, or how many errors there are. One that is a prelude is taken as that, and the others get a tiny one.
compiledLong :: [Text] -> IO (Either Text [Text])
compiledLong = applied (codeGenerator <> ["Files", "Compile"])
  [ "import Bytes", "import Compile", "import Files"
  , "outcome : String -> String"
  , "outcome s = if isPrefixOf (unpack \"module Prelude\") (unpack s) then compiled s \"x = 1\" else compiled \"module Prelude (otherwise) where\\notherwise = True\" s"
  , "compiled prelude s = case Compile.prepare prelude [] of"
  , "  Err e -> said e"
  , "  Ok b -> case Compile.compileModule b (Files.oneFile \"main.prim\") Nothing s of"
  , "    Err e -> said e"
  , "    Ok bytes -> if stringLength (Bytes.toBase64 bytes) > 1000 then \"right\" else \"nothing\""
  , "said : String -> String"
  , "said e = let ls = splitLines e in showInt (length (filter (\\l -> isPrefixOf (unpack \"main.prim:\") (unpack l)) ls)) <> \" errors: \" <> concatStrings (take 1 ls)" ]
  "outcome"
