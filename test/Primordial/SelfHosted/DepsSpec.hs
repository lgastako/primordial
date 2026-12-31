{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the passes over names need (@compiler/Builtins.prim@ and @compiler/Deps.prim@), compared with
-- the Haskell compiler.
module Primordial.SelfHosted.DepsSpec
  ( prop_selfHostedComponents
  , spec_selfHostedDeps
  ) where

import Primordial.Prelude

import Test.Hspec      ( Spec
                       , describe
                       , it
                       , shouldBe
                       )
import Test.QuickCheck ( Gen
                       , Property
                       , choose
                       , counterexample
                       , forAll
                       , ioProperty
                       , shuffle
                       , vectorOf
                       , withMaxSuccess
                       , (===)
                       )

import qualified Data.Text as T

import Primordial.SelfHosted.Run   ( applied )
import Primordial.SelfHosted.Shown ( shown )
import Primordial.Syntax.Builtins  ( builtinDataDecls
                                   , builtinPrimTypes
                                   , builtinSigs
                                   , onlyForPrelude
                                   )
import Primordial.Syntax.Deps      ( components )

-- | Nodes and what they refer to. The value of a node is its key, too.
type Graph = [(Int, [Int])]

prop_selfHostedComponents :: Property
prop_selfHostedComponents = withMaxSuccess 1 . forAll (vectorOf 900 genGraph) $ \graphs -> ioProperty $ do
  found <- applied ["Lexer", "Syntax", "Deps"]
    [ "import Deps (components)"
    , "graphs : [[(Int, [Int])]]"
    , "graphs = " <> show graphs ]
    "\\_ -> show (map (\\g -> components (map (\\(k, ks) -> (k, k, ks)) g)) graphs)" [""]
  pure . counterexample (show graphs) $ found === Right [ shown (map found' graphs) ]
  where
    found' g = components [ (k, k, ks) | (k, ks) <- g ]

-- | Some refer to nodes that there aren't, or to one twice.
genGraph :: Gen Graph
genGraph = do
  n     <- choose (0, 9)
  edges <- choose (0, 2 * n)
  pairs <- vectorOf edges ((,) <$> choose (1, n) <*> choose (1, n + 1))
  shuffle [ (k, [ b | (a, b) <- pairs, a == k ]) | k <- [1 .. n] ]

spec_selfHostedDeps :: Spec
spec_selfHostedDeps = describe "built-ins and dependencies in the language itself" $ do
  it "have the same table of what is built in" $ do
    found <- applied ["Lexer", "Syntax", "Builtins"] ["import Builtins"]
      "\\_ -> show (Builtins.primitiveTypes, Builtins.dataTypes, Builtins.signatures, filter Builtins.onlyForPrelude (map (\\(n, _) -> n) Builtins.signatures))" [""]
    found `shouldBe` Right
      [ "(" <> T.intercalate ", "
          [ shown builtinPrimTypes, shown builtinDataDecls, shown builtinSigs
          , shown (filter onlyForPrelude (map fst builtinSigs)) ] <> ")" ]

  it "find circles, also of a single node" $ do
    found <- applied ["Lexer", "Syntax", "Deps"] ["import Deps (components)"]
      "\\_ -> show (components [('a', 1, [2]), ('b', 2, [3]), ('c', 3, [2]), ('d', 4, [4, 1]), ('e', 5, [9])])" [""]
    found `shouldBe` Right ["[(['e'], False), (['b', 'c'], True), (['a'], False), (['d'], True)]"]

  it "cope with a long chain and a large circle in the stack of a browser" $ do
    found <- applied ["Lexer", "Syntax", "Deps"]
      [ "import Deps (components)", "upTo : Int -> [Int] -> [Int]", "upTo n xs = if n == 0 then xs else upTo (n - 1) (n :: xs)"
      , "sizes : Int -> [(Int, Bool)]"
      , "sizes end = map (\\(xs, circle) -> (length xs, circle)) (components (map (\\n -> (n, n, [if n == 10000 then end else n + 1])) (upTo 10000 [])))" ]
      "\\_ -> show (length (sizes 0), any (\\(_, circle) -> circle) (sizes 0), sizes 1)" [""]
    found `shouldBe` Right ["(10000, False, [(10000, True)])"]
