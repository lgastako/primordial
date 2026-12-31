{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The compiler in the language itself, compared with the seed (@seed/@), which is an older one.
--
-- They have to agree on which programs are right, on types, on where the errors are, and on what programs compute. Modules and the
-- words of errors can differ, or no change to those would be possible without a new seed. When the language is changed on purpose and this
-- notices, replace the seed, and say so in the commit.
module Primordial.SelfHosted.SeedSpec
  ( prop_seedFiles
  , prop_seedGrouping
  , prop_seedKinds
  , prop_seedMistakes
  , prop_seedNames
  , prop_seedOlder
  , prop_seedOperators
  , prop_seedSyntax
  , prop_seedValues
  , prop_seedValuesMistakes
  , spec_seedCorners
  , spec_seedNewConstructors
  , spec_seedOurs
  ) where

import Primordial.Prelude

import Test.Hspec      ( Spec
                       , describe
                       , it
                       , shouldBe
                       , shouldSatisfy
                       )
import Test.QuickCheck ( Gen
                       , Property
                       , conjoin
                       , counterexample
                       , elements
                       , forAllBlind
                       , frequency
                       , ioProperty
                       , vectorOf
                       , withMaxSuccess
                       , (.&&.)
                       , (===)
                       )

import qualified Data.List as L
import qualified Data.Text as T

import Primordial.Own               ( Compiler(..)
                                    , Prelude'(..)
                                    , Request(..)
                                    , Types
                                    , typesBy
                                    , typesFrom
                                    , valueBy
                                    )
import Primordial.SelfHosted.Programs ( genFiles
                                      , genGrouping
                                      , genKinds
                                      , genNames
                                      , genOperators
                                      )
import Primordial.SelfHosted.Run    ( ourRoots )
import Primordial.SelfHosted.Typed  ( acrossModules
                                    , genRunnable
                                    , misplaced
                                    , newConstructors
                                    , runnableCorners
                                    , spoiled
                                    , withOlder
                                    )

-- | What they have to agree on: the places of the errors, or the types. And what @main@ is, if that is asked for.
type Verdict = (Either [Text] Types, Maybe (Either Text Text))

verdicts :: Bool -> [Text] -> Compiler -> IO [Verdict]
verdicts running programs which = for programs $ \p -> do
  types <- evaluate (first places (typesBy which "t" p))
  value <- if running && isRight types then Just <$> evaluate (valueBy which "t" p) else pure Nothing
  pure (types, value)

-- | Where the errors are, in all files of a program.
places :: Text -> [Text]
places e = case [ place | l <- T.lines e, (place, rest) <- [T.breakOn ": error:" l], not (T.null rest) ] of
  [] -> [e]   -- something else went wrong
  ps -> ps

-- | Each program with what the two make of it.
compared :: Bool -> [Text] -> IO [(Text, Verdict, Verdict)]
compared running programs =
  uncurry (L.zip3 programs) <$> concurrently (verdicts running programs Current) (verdicts running programs Seed)

agreed :: [(Text, Verdict, Verdict)] -> Property
agreed results = conjoin [ counterexample (cs p) (current === seed .&&. finished current) | (p, current, seed) <- results ]
  where
    -- If both crash, that is no agreement.
    finished (types, _) = either (not . any ("the compiler failed" `T.isInfixOf`)) (const True) types

-- | Our own programs, without the compiler: "Primordial.CompilerSpec" has the seed compile that.
smallRoots :: IO [Text]
smallRoots = filter (not . ("\nmodule Lexer (" `T.isInfixOf`)) <$> ourRoots

prop_seedValues :: Property
prop_seedValues = withMaxSuccess 1 . forAllBlind (vectorOf 40 genRunnable) $ \programs -> ioProperty $ do
  results <- compared True programs
  let values  = [ v | (_, (_, Just (Right v)), _) <- results ]
      stopped = filter ("runtime error" `T.isPrefixOf`) values
  pure $ conjoin
    [ agreed results
      -- Or it would test less than it seems to. Usually 25 to 35 of the 40 can be run, but at times only 22.
    , counterexample (show (length values) <> " can be run, and these end with an error: " <> show stopped)
        (length values >= 15 && length stopped * 3 < length values) ]

prop_seedValuesMistakes :: Property
prop_seedValuesMistakes = withMaxSuccess 1 . forAllBlind (vectorOf 40 (genRunnable >>= spoiled 0)) $
  ioProperty . map agreed . compared False

-- | Our own programs with a mistake in them.
prop_seedMistakes :: Property
prop_seedMistakes = withMaxSuccess 1 . ioProperty $ smallRoots <&> \roots ->
  forAllBlind (vectorOf 40 (elements roots >>= spoiled 0)) (ioProperty . map agreed . compared False)

-- | How operators are grouped shows in the values of these.
prop_seedGrouping :: Property
prop_seedGrouping = withMaxSuccess 1 . forAllBlind (vectorOf 16 genGrouping) $ \programs -> ioProperty $ do
  results <- compared True programs
  pure $ conjoin (agreed results : [ counterexample (cs p <> show types) (isJust value) | (p, (types, value), _) <- results ])

-- | Most of these are wrong, but not all.
prop_seedOperators, prop_seedNames, prop_seedKinds, prop_seedSyntax :: Property
prop_seedOperators = verdictsOf 600 genOperators
prop_seedNames     = verdictsOf 400 genNames
prop_seedKinds     = verdictsOf 400 genKinds
prop_seedSyntax    = withMaxSuccess 1 . ioProperty $ do
  roots <- smallRoots
  pure . verdictsOf 300 $ frequency [(1, elements roots), (4, genRunnable), (2, genNames)] >>= misplaced

verdictsOf :: Int -> Gen Text -> Property
verdictsOf n gen = withMaxSuccess 1 . forAllBlind (vectorOf n gen) $ ioProperty . map agreed . compared False

prop_seedFiles :: Property
prop_seedFiles = withMaxSuccess 1 . forAllBlind (vectorOf 150 genFiles) $ \programs -> conjoin
  [ counterexample (show p) (verdict Current === verdict Seed)
  | p@(own, others) <- programs
  , let verdict which = first places (typesFrom which (Request Usual "types" "d/p.prim" own [ (n, ("d/" <> cs n <> ".prim", t)) | (n, t) <- others ] Nothing)) ]

-- | Programs with a version that they were made from, which often has fewer constructors.
prop_seedOlder :: Property
prop_seedOlder = withMaxSuccess 1 . forAllBlind (vectorOf 60 (genRunnable >>= withOlder)) $ \pairs -> conjoin
  [ counterexample (cs p) (verdict Current === verdict Seed)
  | p <- pairs, (new, old) <- [T.breakOn "\1" p]
  , let verdict which = first places (typesFrom which (Request Usual "types" "t" new [] (Just (T.drop 1 old)))) ]

spec_seedOurs :: Spec
spec_seedOurs = describe "the compiler and the seed" $
  it "agree about our own programs" $ do
    programs <- smallRoots
    length programs `shouldSatisfy` (> 3)
    results <- compared False programs
    [ (p, a, b) | (p, a, b) <- results, a /= b ] `shouldBe` []

spec_seedCorners :: Spec
spec_seedCorners = describe "the compiler and the seed" $
  it "agree about unusual definitions, and about programs that use the libraries" $ do
    results <- compared True (runnableCorners <> uncurry (<>) acrossModules)
    [ (p, a, b) | (p, a, b) <- results, a /= b ] `shouldBe` []
    length [ () | (_, (_, Just (Right _)), _) <- results ] `shouldSatisfy` (> 20)

spec_seedNewConstructors :: Spec
spec_seedNewConstructors = describe "the compiler and the seed" $
  it "agree about catch-alls that take in new constructors" $ do
    let verdict which (old, new) = first places (typesFrom which (Request None "types" "t" new [] (Just old)))
    [ (new, a, b) | p@(_, new) <- uncurry (<>) newConstructors, let { a = verdict Current p; b = verdict Seed p }, a /= b ] `shouldBe` []
