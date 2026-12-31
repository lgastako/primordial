{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The compiler in the language itself, compared with the seed (@seed/@), which is an older one. This doesn't need v0.
--
-- They have to agree on which programs are right, on types, on where the errors are, and on what programs compute. Modules and the
-- words of errors can differ, or no change to those would be possible without a new seed. When the language is changed on purpose and this
-- notices, replace the seed, and say so in the commit.
module Primordial.SelfHosted.SeedSpec
  ( prop_seedMistakes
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
import Test.QuickCheck ( Property
                       , conjoin
                       , counterexample
                       , elements
                       , forAllBlind
                       , ioProperty
                       , vectorOf
                       , withMaxSuccess
                       , (===)
                       )

import qualified Data.List as L
import qualified Data.Text as T

import Primordial.Own               ( Compiler(..)
                                    , Prelude'(..)
                                    , Request(..)
                                    , Types
                                    , errorsOf
                                    , typesBy
                                    , typesFrom
                                    , valueBy
                                    )
import Primordial.SelfHosted.Run    ( ourRoots )
import Primordial.SelfHosted.Typed  ( acrossModules
                                    , genRunnable
                                    , newConstructors
                                    , runnableCorners
                                    , spoiled
                                    )

-- | What they have to agree on: the places of the errors, or the types. And what @main@ is, if that is asked for.
type Verdict = (Either [Text] Types, Maybe (Either Text Text))

verdicts :: Bool -> [Text] -> Compiler -> IO [Verdict]
verdicts running programs which = for programs $ \p -> do
  types <- evaluate (first places (typesBy which "t" p))
  value <- if running && isRight types then Just <$> evaluate (valueBy which "t" p) else pure Nothing
  pure (types, value)

places :: Text -> [Text]
places e = case errorsOf "t" e of
  [] -> [e]   -- something else went wrong
  es -> map (fst . T.breakOn ": error:") es

-- | Each program with what the two make of it.
compared :: Bool -> [Text] -> IO [(Text, Verdict, Verdict)]
compared running programs =
  uncurry (L.zip3 programs) <$> concurrently (verdicts running programs Current) (verdicts running programs Seed)

agreed :: [(Text, Verdict, Verdict)] -> Property
agreed results = conjoin [ counterexample (cs p) (current === seed) | (p, current, seed) <- results ]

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
