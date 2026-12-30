{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The type checker in the language itself (@compiler/Typecheck.prim@ and what is under it), compared with the
-- Haskell compiler: the same types, and the same errors.
module Primordial.SelfHosted.TypecheckSpec
  ( prop_selfHostedInference
  , spec_selfHostedTypecheck
  ) where

import Primordial.Prelude hiding ( TypeError )

import Test.Hspec ( Spec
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
import qualified Data.Text as T

import Primordial.SelfHosted.Run   ( applied
                                   , examplesIn
                                   , frontEnd
                                   )
import Primordial.SelfHosted.Shown ( Shown(..)
                                   , difference
                                   )
import Primordial.SelfHosted.Typed ( cornerPrograms
                                   , genTyped
                                   , spoiled
                                   )
import Primordial.Syntax           ( fixProgram
                                   , parseFlat
                                   )
import Primordial.Syntax.AST       ( Module )
import Primordial.Syntax.Resolve   ( InScope( inFixities )
                                   , builtinExports
                                   , openly
                                   , resolveNames
                                   , scopeOf
                                   )
import Primordial.Syntax.Scope     ( checkModule )
import Primordial.Typecheck        ( TypeError( TypeError )
                                   , typeCheck
                                   )

typeChecker :: [Text]
typeChecker = frontEnd <> ["Helpers", "Types", "Kinds", "Elaborate", "Unify", "Infer", "Typecheck"]

-- * Modules without a prelude

-- | What the language makes of modules that can only use what is built in: the types, or the errors.
builtinOnly :: [Text] -> IO (Either Text [Text])
builtinOnly = applied typeChecker
  [ "import Fixity", "import Parser", "import Resolve", "import Scope", "import Typecheck", "import Unify (TypeError(..))"
  , "outcome : String -> String"
  , "outcome s = case Parser.parseModules s of"
  , "  Ok [m] -> case Fixity.resolveFixities scope.fixities m of"
  , "    Ok fixed -> case Resolve.resolveNames scope fixed of"
  , "      (errors, m2) -> if null (errors ++ Scope.checkModule (Scope.scopeOf scope) m2) then checked (Typecheck.typeCheck m2) else \"not in scope\""
  , "    Err _ -> \"no parse\""
  , "  _ -> \"no parse\""
  , "scope : Resolve.InScope"
  , "scope = Resolve.openly Resolve.builtinExports"
  , "checked : Show a => Result [TypeError] a -> String"
  , "checked r = case r of"
  , "  Ok types -> \"right \" <> show types"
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
expectedAlone src = either identity checked (typeCheck <$> resolvedAlone src)

prop_selfHostedInference :: Property
prop_selfHostedInference = withMaxSuccess 1 . forAll (vectorOf 300 genProgram) $ \programs ->
  agreeing (builtinOnly programs) programs (map expectedAlone programs)
  where
    genProgram = genTyped >>= \p -> join (elements [pure p, mistaken 0 p, mistaken 30 p])
    -- Most mistakes should be ones that get as far as the type checker.
    mistaken start p = vectorOf 5 (spoiled start p) <&> \ps -> headDef p (filter (isRight . resolvedAlone) ps)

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
  Right types -> "right " <> shown types
  Left es     -> "wrong " <> shown [ (s, message) | TypeError s message <- es ]

spec_selfHostedTypecheck :: Spec
spec_selfHostedTypecheck = describe "the type checker in the language itself" $ do
  it "makes the same of modules without a prelude" $ do
    programs <- (cornerPrograms <>) . filter (\s -> isRight (resolvedAlone s) && not (any (`T.isInfixOf` s) ["class ", "instance ", "deriving", "do\n"])) . concat <$>
      traverse examplesIn ["test/Primordial/TypecheckSpec.hs", "test/Primordial/RecordsSpec.hs", "test/Primordial/ClassesSpec.hs"]
    length programs `shouldSatisfy` (> 150)
    [ (e, drop 28 (T.lines s)) | s <- programs, let e = expectedAlone s, T.take 5 e `notElem` ["right", "wrong"] ] `shouldBe` []
    found <- builtinOnly programs
    map (disagreements programs) found `shouldBe` Right []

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
        programs = [long, mistakes]
    found <- builtinOnly programs
    map (disagreements programs) found `shouldBe` Right []
    map (map (T.take 5)) found `shouldBe` Right ["right", "wrong"]
  where
    disagreements programs fs =
      [ "wrong number of results" | length fs /= length programs ] <>
      [ s <> "\n" <> difference f w | (s, f, w) <- L.zip3 programs fs (map expectedAlone programs), f /= w ]
