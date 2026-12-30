{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The type checker in the language itself (@compiler/Typecheck.prim@ and what is under it), compared with the
-- Haskell compiler: the same types, and the same errors.
module Primordial.SelfHosted.TypecheckSpec
  ( prop_selfHostedInference
  , prop_selfHostedMistakes
  , spec_selfHostedTypecheck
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
                                   , spoiled
                                   )
import Primordial.Syntax           ( fixProgram
                                   , parseFlat
                                   )
import Primordial.Syntax.AST       ( Decl( DData, DFun )
                                   , Module(..)
                                   , Name
                                   , compilerModules
                                   )
import Primordial.Syntax.Resolve   ( InScope( inFixities )
                                   , builtinExports
                                   , openly
                                   , resolveNames
                                   , scopeOf
                                   )
import Primordial.Syntax.Scope     ( checkModule )
import Primordial.Typecheck        ( Scheme
                                   , TypeError( TypeError )
                                   , typeCheckModule
                                   )
import Primordial.Typecheck.Elaborate ( moduleOf )

typeChecker :: [Text]
typeChecker = frontEnd <> ["Helpers", "Types", "Kinds", "Elaborate", "Deriving", "Unify", "Infer", "Classes", "Typecheck"]

-- * Programs with all that they use

-- | The types of the definitions of whole programs, or the errors in them. Those of what comes with the compiler are left out,
-- unless the program begins with @-- all@. This checks the prelude again for each of them, so it is slow.
whole :: [Text] -> IO (Either Text [Text])
whole programs = do
  base  <- preparedBase
  flip inParts programs $ applied typeChecker
    [ "import Load", "import Map (Map)", "import Syntax (Name(..), Module(..), Decl(..), compilerModules, noSpan)", "import Typecheck", "import Types (Scheme)", "import Unify (TypeError(..))"
    , "base = " <> base
    , "outcome : String -> String"
    , "outcome s = case base >>= (\\b -> Load.load b s) of"
    , "  Err _ -> \"no parse\""
    , "  Ok p -> if null p.errors"
    , "    then checked (take 6 (unpack s) == unpack \"-- all\") (Module Nothing [] (concatMap (\\q -> decls q.contents) p.provided ++ concatMap decls p.modules))"
    , "    else \"not in scope\""
    , "decls (Module _ _ ds) = ds"
    , "checked : Bool -> Module -> String"
    , "checked everything m = case Typecheck.typeCheckModule m of"
    , "  Ok (types, m2) -> \"right \" <> show (if everything then types else Map.filterWithKey (\\n _ -> isOwn n) types) <> show (filter (\\d -> everything || isOwnDecl d) (decls m2))"
    , "  Err es -> \"wrong \" <> show (map (\\(TypeError s message) -> (s, message)) es)"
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
  , "import Map (Map)", "import Syntax (Name, Module)", "import Types (Scheme)"
  , "outcome : String -> String"
  , "outcome s = case Parser.parseModules s of"
  , "  Ok [m] -> case Fixity.resolveFixities scope.fixities m of"
  , "    Ok fixed -> case Resolve.resolveNames scope fixed of"
  , "      (errors, m2) -> if null (errors ++ Scope.checkModule (Scope.scopeOf scope) m2) then checked (take 8 (unpack s) == unpack \"-- types\") (Typecheck.typeCheckModule m2) else \"not in scope\""
  , "    Err _ -> \"no parse\""
  , "  _ -> \"no parse\""
  , "scope : Resolve.InScope"
  , "scope = Resolve.openly Resolve.builtinExports"
  , "checked : Bool -> Result [TypeError] (Map Name Scheme, Module) -> String"
  , "checked onlyTypes r = case r of"
  , "  Ok (types, m) -> \"right \" <> (if onlyTypes then show types else show (types, m))"
  , "  Err es -> \"wrong \" <> show (map (\\(TypeError s message) -> (s, message)) es)" ]
  "outcome"

resolvedAlone :: Text -> Either Text Module
resolvedAlone src = do
  flat  <- first (const "no parse") (parseFlat "t" src)
  fixed <- first (const "no parse") (fixProgram (inFixities scope) flat)
  case resolveNames scope fixed of
    (errs, m) | null errs, null (checkModule (scopeOf scope) m) -> Right m
    _                                                          -> Left "not in scope"
  where
    scope = openly builtinExports

expectedAlone :: Text -> Text
expectedAlone src = either identity (if "-- types" `T.isPrefixOf` src then checked . map fst else checked) (typeCheckModule <$> resolvedAlone src)

prop_selfHostedInference :: Property
prop_selfHostedInference = withMaxSuccess 1 . forAll (vectorOf 300 genProgram) $ \programs ->
  agreeing (builtinOnly programs) programs (map expectedAlone programs)
  where
    genProgram = elements [False, True] >>= genTyped >>= \p -> join (elements [pure p, mistaken 0 p, mistaken 30 p])
    -- Most mistakes should be ones that get as far as the type checker.
    mistaken start p = vectorOf 5 (spoiled start p) <&> \ps -> headDef p (filter (isRight . resolvedAlone) ps)

-- | Our own programs with a name or literal exchanged for another one of the same program.
prop_selfHostedMistakes :: Property
prop_selfHostedMistakes = withMaxSuccess 1 . ioProperty $ ourRoots <&> \programs ->
  forAll (vectorOf 32 (elements (map code programs) >>= spoiled 0)) $ \spoilt ->
    let wrong = [ (p, w) | p <- spoilt, let w = expectedWhole p, T.take 5 w `elem` ["right", "wrong"] ]
    in agreeing (whole (map fst wrong)) (map fst wrong) (map snd wrong)
  where
    -- An exchange in a comment is none.
    code = T.unlines . filter (not . T.isPrefixOf "--" . T.stripStart) . T.lines

-- | Whether all results are what they should be, with the kinds of results and errors.
agreeing :: IO (Either Text [Text]) -> [Text] -> [Text] -> Property
agreeing run programs wanted = ioProperty $ run <&> \case
  Left e   -> counterexample (cs e) (property False)
  Right fs -> tabulate "outcomes" (map (T.unpack . T.takeWhile (/= ' ')) wanted) . tabulate "errors" (concatMap messages wanted) . conjoin $
    counterexample "wrong number of results" (length fs == length programs) :
    [ counterexample (cs (s <> "\n" <> difference f w)) (f == w) | (s, f, w) <- L.zip3 programs fs wanted ]
  where
    -- The first words of each, without the names.
    messages w = ordNub [ T.unpack (T.unwords (take 7 (filter (T.all (/= '\'')) (T.words (T.takeWhile (`notElem` ("\"\\" :: [Char])) m))))) | m <- drop 1 (T.splitOn "), \"" w), "wrong" `T.isPrefixOf` w ]

checked :: Shown a => Either [TypeError] a -> Text
checked = \r -> case r of
  Right types -> "right " <> renumbered (shown types)
  Left es     -> "wrong " <> shown [ (s, message) | TypeError s message <- es ]

expectedWhole :: Text -> Text
expectedWhole src = case resolveProgram Exported "t" src of
  Left _ -> "no parse"
  Right r
    | not (null (resolvedErrors r)) -> "not in scope"
    | otherwise -> checked . map own . typeCheckModule . Module Nothing [] $
        foldMap providedDecls (resolvedProvided r) <> foldMap moduleDecls (resolvedModules r)
  where
    own (types, m) = Joined (Map.filterWithKey (\n _ -> isOwn n) types) (filter ownDecl (moduleDecls m))
    isOwn n = "-- all" `T.isPrefixOf` src || moduleOf n `notElem` compilerModules
    ownDecl = \case
      DFun _ n _      -> isOwn n
      DData _ n _ _ _ -> isOwn n
      _               -> "-- all" `T.isPrefixOf` src

-- | The types and declarations of a program.
data Joined = Joined (Map Name Scheme) [Decl]

instance Shown Joined where
  shown (Joined types ds) = shown types <> shown ds
  shownArg                = shown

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
  it "makes the same of modules without a prelude" $ do
    programs <- judged expectedAlone . (cornerPrograms <>) . filter (\s -> isRight (resolvedAlone s) && not (any (`T.isInfixOf` s) ["do\n"])) . concat <$>
      traverse examplesIn ["test/Primordial/TypecheckSpec.hs", "test/Primordial/RecordsSpec.hs", "test/Primordial/ClassesSpec.hs"]
    length programs `shouldSatisfy` (> 150)
    [ (e, T.unlines (reverse (take 8 (reverse (T.lines s))))) | (s, e) <- programs, T.take 5 e `notElem` ["right", "wrong"] ] `shouldBe` []
    agree builtinOnly programs

spec_selfHostedTypecheckSpecs :: Spec
spec_selfHostedTypecheckSpecs = describe "the type checker in the language itself" $
  it "makes the same of programs with classes, and of wrong ones" $ do
    programs <- filter ((`elem` ["right", "wrong"]) . T.take 5 . snd) . judged expectedWhole . (["data T = T\nf = T <> T\ng = T == T\nh = show f"] <>) . concat <$> traverse examplesIn
      [ "test/Primordial/" <> f <> "Spec.hs" | f <- ["Classes", "Typecheck", "Records", "Eff", "Typecheck/Exhaustive"] ]
    length programs `shouldSatisfy` (> 100)
    agree whole programs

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
