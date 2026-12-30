{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The type checker in the language itself (@compiler/Typecheck.prim@ and what is under it), compared with the
-- Haskell compiler: the same types, and the same errors.
module Primordial.SelfHosted.TypecheckSpec
  ( prop_selfHostedInference
  , prop_selfHostedMistakes
  , spec_selfHostedTypecheck
  , spec_selfHostedTypecheckClasses
  , spec_selfHostedTypecheckLong
  , spec_selfHostedTypecheckOurs
  , spec_selfHostedTypecheckSpecs
  ) where

import Primordial.Prelude hiding ( TypeError )

import Test.Hspec ( Expectation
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
                       , forAll
                       , ioProperty
                       , property
                       , tabulate
                       , vectorOf
                       , withMaxSuccess
                       )

import qualified Data.List as L
import qualified Data.Map.Strict as Map
import qualified Data.Text as T

import Primordial.Compile          ( Access( Exported )
                                   , Provided(..)
                                   , Resolved(..)
                                   , parseOld
                                   , resolveProgram
                                   )
import Primordial.SelfHosted.Run   ( applied
                                   , examplesIn
                                   , frontEnd
                                   , ourRoots
                                   , preparedBase
                                   , usingAll
                                   )
import Primordial.SelfHosted.Shown ( Shown(..)
                                   , difference
                                   )
import Primordial.SelfHosted.Typed ( classBasis
                                   , cornerPrograms
                                   , genTyped
                                   , newConstructors
                                   , spoiled
                                   , withOlder
                                   )
import Primordial.Syntax           ( fixProgram
                                   , parseFlat
                                   )
import Primordial.Syntax.AST       ( Decl( DData, DFun )
                                   , Module(..)
                                   , Name( Global )
                                   , Span
                                   , compilerModules
                                   , preludeModule
                                   )
import Primordial.Syntax.Resolve   ( InScope( inFixities )
                                   , builtinExports
                                   , openly
                                   , resolveNames
                                   , scopeOf
                                   )
import Primordial.Syntax.Scope     ( checkModule )
import Primordial.Typecheck        ( ExhaustiveError( ExhaustiveError )
                                   , Old
                                   , TypeError( TypeError )
                                   , checkExhaustive
                                   , checkNewConstructors
                                   , typeCheckModule
                                   )
import Primordial.Typecheck.Elaborate ( moduleOf )

typeChecker :: [Text]
typeChecker = frontEnd <> ["Helpers", "Types", "Kinds", "Elaborate", "Deriving", "Unify", "Infer", "Classes", "Typecheck", "Parts", "Exhaustive", "NewConstructors", "Check"]

-- * Programs with all that they use

-- | The types of the definitions of whole programs, or the errors in them. Those of what comes with the compiler are left out,
-- unless the program begins with @-- all@. This checks the prelude again for each of them, so it is slow.
whole :: [Text] -> IO (Either Text [Text])
whole programs = do
  base  <- preparedBase
  flip inParts programs $ applied typeChecker
    [ "import Check (Checked(..), Wrong(..))", "import Exhaustive (ExhaustiveError(..))", "import Load", "import Map (Map)", "import NewConstructors", "import Parser"
    , "import Syntax (Name(..), Module(..), Decl(..), compilerModules)", "import Unify (TypeError(..))"
    , "base = " <> base
    , "outcome : String -> String"
    , "outcome text = case (base, splitOn '\\u{1}' (unpack text)) of"
    , "  (Ok b, [s]) -> outcomeOf (pack s) (Check.check b Nothing (pack s))"
    , "  (Ok b, s :: old :: _) -> outcomeOf (pack s) (Check.check b (mapOld (Parser.parseModules (pack old))) (pack s))"
    , "  _ -> \"no base\""
    , "mapOld r = case r of"
    , "  Ok ms -> Just (NewConstructors.oldVersion ms)"
    , "  Err _ -> Nothing"
    , "outcomeOf s r = let everything = take 6 (unpack s) == unpack \"-- all\" in case r of"
    , "  Ok c -> \"right \" <> show (if everything then c.types else Map.filterWithKey (\\n _ -> isOwn n) c.types) <> show (filter (\\d -> everything || isOwnDecl d) (decls c.elaborated))"
    , "  Err (NotLoaded _) -> \"no parse\""
    , "  Err (NotInScope _) -> \"not in scope\""
    , "  Err (NotTyped m es) -> \"wrong \" <> ours m <> show (map (\\(TypeError at message) -> (at, message)) es)"
    , "  Err (NotExhaustive m es) -> \"partial \" <> ours m <> show (map (\\(ExhaustiveError at message) -> (at, message)) es)"
    , "  Err (NotNamed es) -> \"unnamed \" <> show (map (\\(ExhaustiveError at message) -> (at, message)) es)"
    , "ours m = if m == Nothing then \"\" else show m"
    , "decls (Module _ _ ds) = ds"
    , "isOwnDecl d = case d of"
    , "  DFun _ n _ -> isOwn n"
    , "  DData _ n _ _ _ -> isOwn n"
    , "  _ -> False"
    , "isOwn n = case n of"
    , "  Global m _ -> not (elem m compilerModules)"
    , "  _ -> True" ]
    "outcome"

-- | Does this for several parts of the sources at the same time.
inParts :: ([Text] -> IO (Either Text [Text])) -> [Text] -> IO (Either Text [Text])
inParts run sources = do
  found <- traverse wait =<< traverse (async . run) (filter (not . null) parts)
  -- Taking the first of each part, then the second, and so on, is the order of the sources.
  pure (map renumbered . concat . L.transpose <$> sequenceA found)
  where
    count = 4 :: Int
    parts = [ [ x | (k, x) <- zip [0 ..] sources, k `mod` count == i ] | i <- [0 .. count - 1] ]

-- * Modules without a prelude

-- | What the language makes of modules that can only use what is built in: the types and the elaborated module, or the errors. The
-- module isn't shown if the source begins with @-- types@.
builtinOnly :: [Text] -> IO (Either Text [Text])
builtinOnly = inParts $ applied typeChecker
  [ "import Fixity", "import Parser", "import Resolve", "import Scope", "import Typecheck", "import Unify (TypeError(..))"
  , "import Map (Map)", "import Syntax (Name(..), Module)", "import Types (Scheme)"
  , "import Exhaustive (ExhaustiveError(..), checkExhaustive)", "import NewConstructors"
  , "outcome : String -> String"
  , "outcome text = case splitOn '\\u{1}' (unpack text) of"
  , "  [s] -> outcomeOf (pack s) \"\""
  , "  s :: old :: _ -> outcomeOf (pack s) (pack old)"
  , "  [] -> \"\""
  , "outcomeOf s old = case Parser.parseModules s of"
  , "  Ok [m] -> case Fixity.resolveFixities scope.fixities m of"
  , "    Ok fixed -> case Resolve.resolveNames scope fixed of"
  , "      (errors, m2) -> if null (errors ++ Scope.checkModule (Scope.scopeOf scope) m2) then checked (take 8 (unpack s) == unpack \"-- types\") old m2 else \"not in scope\""
  , "    Err _ -> \"no parse\""
  , "  _ -> \"no parse\""
  , "scope : Resolve.InScope"
  , "scope = Resolve.openly Resolve.builtinExports"
  , "checked : Bool -> String -> Module -> String"
  , "checked onlyTypes old m = case Typecheck.typeCheckModule m of"
  , "  Err es -> \"wrong \" <> show (map (\\(TypeError s message) -> (s, message)) es)"
  , "  Ok (types, m2) -> case (map plain (checkExhaustive (Global \"Prelude\" \"otherwise\") m2), map plain (since old m)) of"
  , "    (missing, new) -> (if not (null missing) then \"partial \" else if not (null new) then \"unnamed \" else \"right \")"
  , "      <> (if onlyTypes then show types else show (types, m2)) <> show missing <> show new"
  , "plain (ExhaustiveError s message) = (s, message)"
  , "since old m = case Parser.parseModules old of"
  , "  Ok ms -> NewConstructors.checkNewConstructors (NewConstructors.oldVersion ms) m"
  , "  Err _ -> []" ]
  "outcome"

resolvedAlone :: Text -> Either Text Module
resolvedAlone source = do
  flat  <- first (const "no parse") (parseFlat "t" (fst (versions source)))
  fixed <- first (const "no parse") (fixProgram (inFixities scope) flat)
  case resolveNames scope fixed of
    (errs, m) | null errs, null (checkModule (scopeOf scope) m) -> Right m
    _                                                          -> Left "not in scope"
  where
    scope = openly builtinExports

expectedAlone :: Text -> Text
expectedAlone source = either identity outcome (resolvedAlone source)
  where
    outcome m = case typeCheckModule m of
      Left es           -> wrong es
      Right (types, m') ->
        let missing = partial (checkExhaustive (Global preludeModule "otherwise") m')
            new     = partial (foldMap (`checkNewConstructors` m) (snd (versions source)))
        in (if not (null missing) then "partial " else if not (null new) then "unnamed " else "right ")
             <> renumbered (if "-- types" `T.isPrefixOf` source then shown types else shown (types, m')) <> shown missing <> shown new

-- | A source can have an older version of itself after it.
versions :: Text -> (Text, Maybe Old)
versions source = case T.splitOn "\1" source of
  s : old : _ -> (s, rightToMaybe (parseOld "old" old))
  _           -> (source, Nothing)

wrong :: [TypeError] -> Text
wrong es = "wrong " <> shown [ (s, message) | TypeError s message <- es ]

partial :: [ExhaustiveError] -> [(Span, Text)]
partial es = [ (s, message) | ExhaustiveError s message <- es ]

prop_selfHostedInference :: Property
prop_selfHostedInference = withMaxSuccess 1 . forAll (vectorOf 300 genProgram) $ \programs ->
  agreeing (builtinOnly programs) programs (map expectedAlone programs)
  where
    genProgram = elements [False, True] >>= genTyped >>= \p -> join (elements [pure p, withOlder p, mistaken 0 p, mistaken 30 p])
    -- Most mistakes should be ones that get as far as the type checker.
    mistaken start p = vectorOf 5 (spoiled start p) <&> \ps -> headDef p (filter (isRight . resolvedAlone) ps)

-- | Our own programs with a name or literal exchanged for another one of the same program.
prop_selfHostedMistakes :: Property
prop_selfHostedMistakes = withMaxSuccess 1 . ioProperty $ ourRoots <&> \programs ->
  forAll (vectorOf 32 (elements (map code programs) >>= \p -> join (elements [spoiled 0 p, spoiled 0 p, withOlder p]))) $ \spoilt ->
    let programs' = [ (p, w) | p <- spoilt, let w = expectedWhole p, isChecked w ]
    in agreeing (whole (map fst programs')) (map fst programs') (map snd programs')
  where
    -- An exchange in a comment is none.
    code = T.unlines . filter (not . T.isPrefixOf "--" . T.stripStart) . T.lines

-- | Whether a program got as far as the type checker.
isChecked :: Text -> Bool
isChecked w = T.takeWhile (/= ' ') w `elem` ["right", "wrong", "partial", "unnamed"]

-- | Whether all results are what they should be, with the kinds of results and errors.
agreeing :: IO (Either Text [Text]) -> [Text] -> [Text] -> Property
agreeing run programs wanted = ioProperty $ run <&> \case
  Left e   -> counterexample (cs e) (property False)
  Right fs -> tabulate "outcomes" (map (T.unpack . T.takeWhile (/= ' ')) wanted) . tabulate "errors" (concatMap messages wanted) . conjoin $
    counterexample "wrong number of results" (length fs == length programs) :
    [ counterexample (cs (s <> "\n" <> difference f w)) (f == w) | (s, f, w) <- L.zip3 programs fs wanted ]
  where
    -- The first words of each, without the names.
    messages w = ordNub [ T.unpack (T.unwords (take 7 (filter (T.all (/= '\'')) (T.words (T.takeWhile (`notElem` ("\"\\" :: [Char])) m))))) | m <- drop 1 (T.splitOn "), \"" w), not ("right" `T.isPrefixOf` w) ]

expectedWhole :: Text -> Text
expectedWhole source = case resolveProgram Exported "t" src of
  Left _ -> "no parse"
  Right r
    | not (null (resolvedErrors r)) -> "not in scope"
    | otherwise -> outcome . Module Nothing [] $ foldMap providedDecls (resolvedProvided r) <> foldMap moduleDecls (resolvedModules r)
  where
    (src, old) = versions source
    outcome m = case typeCheckModule m of
      Left es -> wrong es
      Right (types, m')
        | es@(_ : _) <- partial (checkExhaustive (Global preludeModule "otherwise") m') -> "partial " <> shown es
        | es@(_ : _) <- partial (foldMap (`checkNewConstructors` m) old)                -> "unnamed " <> shown es
        | otherwise -> "right " <> renumbered (shown (Map.filterWithKey (\n _ -> isOwn n) types) <> shown (filter ownDecl (moduleDecls m')))
    isOwn n = "-- all" `T.isPrefixOf` src || moduleOf n `notElem` compilerModules
    ownDecl = \case
      DFun _ n _      -> isOwn n
      DData _ n _ _ _ -> isOwn n
      _               -> "-- all" `T.isPrefixOf` src

-- These are separate, so that they can run at the same time.

spec_selfHostedTypecheckOurs :: Spec
spec_selfHostedTypecheckOurs = describe "the type checker in the language itself" $
  it "makes the same of all the programs that we have" $ do
    programs <- judged expectedWhole . (("-- all\n" <> usingAll) :) <$> ourRoots
    length programs `shouldSatisfy` (> 5)
    agree whole programs
    filter (/= "right") (map (T.take 5 . snd) programs) `shouldBe` []

spec_selfHostedTypecheck :: Spec
spec_selfHostedTypecheck = describe "the type checker in the language itself" $ do
  it "finds the same catch-alls that take in what is new" $ do
    let programs = judged expectedAlone . map (\(old, new) -> new <> "\1" <> old)
        (some', none') = bimap programs programs newConstructors
    agree builtinOnly (some' <> none')
    [ p | p@(_, w) <- some', not ("unnamed" `T.isPrefixOf` w) ] `shouldBe` []
    [ p | p@(_, w) <- none', "unnamed" `T.isPrefixOf` w || not (isChecked w) ] `shouldBe` []

  it "makes the same of modules without a prelude" $ do
    programs <- judged expectedAlone . (cornerPrograms <>) . filter (\s -> isRight (resolvedAlone s) && not (any (`T.isInfixOf` s) ["do\n"])) . concat <$>
      traverse examplesIn ["test/Primordial/TypecheckSpec.hs", "test/Primordial/RecordsSpec.hs", "test/Primordial/ClassesSpec.hs"]
    length programs `shouldSatisfy` (> 150)
    [ (e, T.unlines (reverse (take 8 (reverse (T.lines s))))) | (s, e) <- programs, not (isChecked e) ] `shouldBe` []
    agree builtinOnly programs

spec_selfHostedTypecheckSpecs :: Spec
spec_selfHostedTypecheckSpecs = describe "the type checker in the language itself" $
  it "makes the same of programs with records, wrong types and missing cases" $ do
    programs <- filter (isChecked . snd) . judged expectedWhole . concat <$> traverse examplesIn
      [ "test/Primordial/" <> f <> "Spec.hs" | f <- ["Typecheck", "Records", "Eff", "Typecheck/Exhaustive"] ]
    length programs `shouldSatisfy` (> 100)
    agree whole programs

spec_selfHostedTypecheckClasses :: Spec
spec_selfHostedTypecheckClasses = describe "the type checker in the language itself" $ do
  it "says if something is wrong with what comes with the compiler, whatever is wrong with the program" $ do
    found <- applied typeChecker
      [ "import Check (Wrong(..))", "import Load"
      , "outcome : String -> String"
      , "outcome library = case Load.prepare \"module Prelude (yes) where\\nyes = 1\" [(\"List\", library)] of"
      , "  Err e -> show e"
      , "  Ok b -> case Check.check b Nothing \"import List\\nmain = 'c' + 1\" of"
      , "    Ok _ -> \"right\""
      , "    Err (NotTyped m es) -> \"wrong \" <> show (m, length es)"
      , "    Err (NotExhaustive m es) -> \"partial \" <> show (m, length es)"
      , "    Err e -> show e" ]
      "outcome"
      [ "module List (one) where\none = 1 + " <> x | x <- ["1", "'c'", "(\\1 -> 2) 1"] ]
    found `shouldBe` Right [ "wrong (Nothing, 1)", "wrong (Just \"List\", 1)", "partial (Just \"List\", 1)" ]
  it "makes the same of programs with classes, and of wrong ones" $ do
    programs <- filter (isChecked . snd) . judged expectedWhole . (["data T = T\nf = T <> T\ng = T == T\nh = show f", "data T = A | B\ninstance Show T where\n  show A = \"\"", derived <> "\1" <> derived, derived <> "\1data T = A | B", derived <> "\1data T = A | B\nf A = 1", "data T = A | B | C" <> shows' <> "\1data T = A | B" <> shows'] <>) . concat <$> traverse examplesIn
      ["test/Primordial/ClassesSpec.hs"]
    length programs `shouldSatisfy` (> 50)
    agree whole programs
  where
    shows'  = "\ninstance Show T where\n  show A = \"a\"\n  show _ = \"b\"\n"
    derived = "data T = A | B | C deriving (Eq, Ord, Show)\nf A = 1\nf _ = 2"

spec_selfHostedTypecheckLong :: Spec
spec_selfHostedTypecheckLong = describe "the type checker in the language itself" $
  it "copes with long programs in the stack of a browser" $ do
    let times n f = map f [1 .. n :: Int]
        long = T.unlines $
          times 1000 (\i -> "f" <> show i <> " x = " <> (if i == 1 then "x" else "f" <> show (i - 1) <> " (x + 1)"))
          <> [ "g : Int -> Int" ] <> times 1000 (\i -> "g " <> show i <> " = f" <> show i <> " " <> show i) <> [ "g _ = 0" ]
          <> [ "h x = case x of" ] <> times 1000 (\i -> "  " <> show i <> " -> " <> show i) <> [ "  _ -> 0" ]
          <> [ "k = let" ] <> times 1000 (\i -> "    a" <> show i <> " = " <> (if i == 1 then "1" else "a" <> show (i - 1))) <> [ "  in [" <> T.intercalate ", " (times 1000 (\i -> "a" <> show i)) <> "]" ]
          <> [ "l x" ] <> times 1000 (\i -> "  | x == " <> show i <> " = 'c'") <> [ "  | otherwise = 'd'" ]
          -- All of these refer to each other.
          <> times 1000 (\i -> "m" <> show i <> " x = m" <> show (i `mod` 1000 + 1) <> " x")
          <> times 1000 (\i -> "data T" <> show i <> " a = C" <> show i <> " a (T" <> show (i `mod` 1000 + 1) <> " a)")
        mistakes = T.unlines (times 1000 (\i -> "f" <> show i <> " = 'c' + " <> show i) <> times 1000 (\i -> "g" <> show i <> " : D" <> " Int -> Int\ng" <> show i <> " = 1") <> ["data D = D"])
        -- What a block becomes is too deep to be printed.
        block  = "-- types\n" <> classBasis <> T.unlines ([ "a = do" ] <> times 1000 (\i -> if even i then "  say " <> show i else "  x" <> show i <> " <- query \"\"") <> [ "  pure x999" ])
        classy = classBasis <> T.unlines (
          [ "data Big = " <> T.intercalate " | " (times 300 (\i -> "B" <> show i <> (if even i then " Int" else ""))) <> " deriving (Eq, Ord, Show)" ]
          <> times 500 (\i -> "data S" <> show i <> " = S" <> show i <> "\ninstance Show S" <> show i <> " where\n  show _ = \"\"")
          <> times 500 (\i -> "c" <> show i <> " x = " <> (if i == 1 then "show x" else "c" <> show (i - 1) <> " x <> show (x == x)")) )
        programs = judged expectedAlone [long, mistakes, classy, block]
    agree builtinOnly programs
    map (T.take 5 . snd) programs `shouldBe` ["right", "wrong", "right", "right"]

-- | With the parameters for dictionaries numbered in the order in which they come. Their numbers are those of all variables that
-- were made, and the two compilers don't have to make the same ones.
renumbered :: Text -> Text
renumbered t = case T.splitOn "\"dictionary " t of
  []            -> ""
  start : parts -> T.concat (start : snd (L.mapAccumL number Map.empty parts))
  where
    number seen part = case T.span isDigit part of
      ("", _)      -> (seen, "\"dictionary " <> part)
      (n, rest) -> let i = Map.findWithDefault (Map.size seen) n seen
                      in (Map.insert n i seen, "\"dictionary " <> show i <> rest)

-- | Sources with what the Haskell compiler makes of them.
judged :: (Text -> Text) -> [Text] -> [(Text, Text)]
judged expected sources = [ (s, expected s) | s <- sources ]

agree :: ([Text] -> IO (Either Text [Text])) -> [(Text, Text)] -> Expectation
agree run programs = do
  found <- run (map fst programs)
  map disagreements found `shouldBe` Right []
  where
    disagreements fs =
      [ "wrong number of results" | length fs /= length programs ] <>
      [ s <> "\n" <> difference f w | ((s, w), f) <- zip programs fs, f /= w ]
