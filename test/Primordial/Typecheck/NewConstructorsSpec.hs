{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.Typecheck.NewConstructorsSpec
  ( prop_nothingIsNewInTheSameProgram
  , spec_new_constructors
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
                       , forAll
                       , withMaxSuccess
                       , (===)
                       )

import qualified Data.Text as T

import Primordial.Own              ( checkProgram
                                   , checkProgramSince
                                   )
import Primordial.SelfHosted.Typed ( genRunnable )

-- | The errors of a program that was made from another, or "" if there are none.
since :: [Text] -> [Text] -> Text
since old new = either identity (const "") (checkProgramSince (T.unlines old) "t" (T.unlines new))

accepts :: [Text] -> [Text] -> Expectation
accepts old new = since old new `shouldBe` ""

reports :: Text -> [Text] -> [Text] -> Expectation
reports why old new = since old new `shouldSatisfy` T.isInfixOf why

prop_nothingIsNewInTheSameProgram :: Property
prop_nothingIsNewInTheSameProgram = withMaxSuccess 40 . forAll genRunnable $ \p ->
  checkProgramSince p "t" p === checkProgram "t" p

before, after, canLogin :: [Text]
before   = [ "data Status = Active | Gone" ]
after    = [ "data Status = Active | Trial Int | Gone" ]
canLogin = [ "canLogin : Status -> Bool", "canLogin s = case s of", "  Active -> True", "  _ -> False" ]

spec_new_constructors :: Spec
spec_new_constructors = describe "new constructors" $ do
  it "must be named where a catch-all would take them in" $ do
    since (before <> canLogin) (after <> canLogin) `shouldBe`
      "t:5:3: error:\n  'Trial' is new in the type Status, and this catch-all takes it in\n\
      \  (write a case for 'Trial' before it, also if that does the same)"
    accepts (before <> canLogin) (after <> [ "canLogin s = case s of", "  Active -> True", "  Trial _ -> False", "  _ -> False" ])
    -- and are no longer new in the version after that
    accepts (after <> canLogin) (after <> canLogin)
  it "are reported together" $
    reports "'Paused', 'Trial' are new in the type Status, and this catch-all takes them in" (before <> canLogin)
      ([ "data Status = Active | Trial | Paused | Gone" ] <> canLogin)
  it "are noticed if others were removed, or if one was renamed" $
    reports "'Ended' is new" (before <> canLogin) ([ "data Status = Active | Ended" ] <> canLogin)
  it "are noticed in functions with several equations, and with a variable as the catch-all" $
    for_ [ "_", "other" ] $ \p -> do
      let f = [ "f : Status -> Int -> Int", "f Active 1 = 1", "f " <> p <> " _ = 2" ]
      reports "t:4:1: error:\n  'Trial' is new" (before <> f) (after <> f)
  it "are noticed in the methods of an instance, also in another module" $ do
    let program ds = [ "import A", "main = A.isFine A.Active", "module A (Status(..), Fine(..)) where", "class Fine a where", "  isFine : a -> Bool" ] <> ds
          <> [ "instance Fine Status where", "  isFine Active = True", "  isFine _ = False" ]
    reports "t:9:3: error:\n  'Trial' is new" (program before) (program after)
  it "are noticed inside of other patterns" $ do
    let both = [ "f a b = case (a, b) of", "  (Active, Active) -> 1", "  (Gone, _) -> 2", "  _ -> 3" ]
        inner = [ "f m = case m of", "  Nothing -> 0", "  Just Active -> 1", "  Just _ -> 2" ]
        inList = [ "f xs = case xs of", "  Active :: _ -> 1", "  _ -> 2" ]
        literal = [ "f p = case p of", "  (1, Active) -> 1", "  (1, _) -> 2", "  _ -> 3" ]
    for_ [ (both, "t:5:3:"), (inner, "t:5:3:"), (inList, "t:4:3:"), (literal, "t:4:3:") ] $ \(f, place) -> do
      reports "'Trial' is new" (before <> f) (after <> f)
      since (before <> f) (after <> f) `shouldSatisfy` T.isPrefixOf place
    accepts (before <> both) (after <> [ "f a b = case (a, b) of", "  (Active, Active) -> 1", "  (Gone, _) -> 2", "  (Trial _, _) -> 3", "  (Active, Trial _) -> 3", "  _ -> 3" ])
  it "count as named if the case has a guard" $
    accepts (before <> canLogin) (after <> [ "canLogin s = case s of", "  Active -> True", "  Trial n | n > 0 -> True", "  _ -> False" ])
  it "are noticed in local definitions, do blocks and instances" $ do
    let local' = [ "f x = g x", "  where", "    g Active = 1", "    g _ = 2" ]
        inDo   = [ "f m = do", "  s <- m", "  let n = case s of", "        Active -> 1", "        _ -> 2", "  Just n" ]
        inst   = [ "instance Show Status where", "  show Active = \"a\"", "  show _ = \"b\"" ]
    for_ [ local', inDo, inst ] $ \f -> reports "'Trial' is new" (before <> f) (after <> f)
  it "don't matter where nothing is taken apart, or in a definition that is new itself" $ do
    accepts (before <> [ "f x = 1" ]) (after <> [ "f x = 1" ])
    accepts (before <> [ "f x _ = case x of", "  Just s -> 1", "  _ -> 2" ]) (after <> [ "f x _ = case x of", "  Just s -> 1", "  _ -> 2" ])
    accepts before (after <> canLogin)
  it "don't matter in a type that is new itself, or in derived instances" $ do
    accepts canLogin' (canLogin' <> [ "data Other = A | B", "g : Other -> Int", "g A = 1", "g _ = 2" ])
    accepts [ "data T = A | B deriving (Eq, Ord, Show)" ] [ "data T = A | B | C deriving (Eq, Ord, Show)" ]
  it "belong to the type of the same module" $ do
    let shapes cons = [ "import Shapes", "f s = case s of", "  Shapes.Dot -> 1", "  _ -> 2", "module Shapes (Shape(..)) where", "data Shape = " <> cons ]
    reports "'Line' is new in the type Shape" (shapes "Dot | Box") (shapes "Dot | Box | Line")
    accepts (shapes "Dot | Box" <> [ "module Lines (Shape(..)) where", "data Shape = Zig" ])
            (shapes "Dot | Box" <> [ "module Lines (Shape(..)) where", "data Shape = Zig | Zag" ])
  where
    canLogin' = before <> canLogin
