{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The library modules @Map@ and @Set@, compared with those of Haskell.
module Primordial.MapSpec
  ( prop_map
  , spec_map
  ) where

import Primordial.Prelude

import Test.Hspec       ( Spec
                        , describe
                        , it
                        , shouldBe
                        , shouldSatisfy
                        )
import Test.QuickCheck  ( Gen
                        , Property
                        , choose
                        , counterexample
                        , forAll
                        , ioProperty
                        , listOf
                        , oneof
                        , property
                        , resize
                        , vectorOf
                        , withMaxSuccess
                        , (===)
                        )

import qualified Data.Map.Strict as Map
import qualified Data.Text       as T

import Primordial.Run   ( runMain
                        , runMainInStack
                        )

-- | Something to do with a map. It is shown as the language writes it, too.
data Step
  = Insert Int Int
  | InsertWith Int Int
  | Delete Int
  | FromList [(Int, Int)]
  | FromListWith [(Int, Int)]
  | Union [(Int, Int)]
  | UnionTo [(Int, Int)]
  | UnionWith [(Int, Int)]
  | Difference [(Int, Int)]
  | Intersection [(Int, Int)]
  | IntersectionOf [(Int, Int)]
  | FilterWithKey Int
  | MapMaybe Int
  | MapWithKey
  | MapKeys Int
  | Map Int
  deriving (Show)

genStep :: Gen Step
genStep = oneof
  [ Insert <$> key <*> key, InsertWith <$> key <*> key, Delete <$> key, Delete <$> key
  , FromList <$> entries, FromListWith <$> entries, Union <$> entries, UnionTo <$> entries, UnionWith <$> entries
  , Difference <$> entries, Intersection <$> entries, IntersectionOf <$> entries
  , FilterWithKey <$> choose (2, 5), MapMaybe <$> choose (2, 5), pure MapWithKey, MapKeys <$> choose (1, 3), Map <$> key ]
  where
    key     = choose (-60, 60)
    entries = choose (0, 80) >>= \n -> resize n (listOf ((,) <$> key <*> key))

apply :: Map Int Int -> Step -> Map Int Int
apply m step = case step of
  Insert k x        -> Map.insert k x m
  InsertWith k x    -> Map.insertWith (-) k x m
  Delete k          -> Map.delete k m
  FromList xs       -> Map.fromList xs
  FromListWith xs   -> Map.fromListWith (-) xs
  Union xs          -> Map.union m (Map.fromList xs)
  UnionTo xs        -> Map.union (Map.fromList xs) m
  UnionWith xs      -> Map.unionWith (-) m (Map.fromList xs)
  Difference xs     -> Map.difference m (Map.fromList xs)
  Intersection xs   -> Map.intersection m (Map.fromList xs)
  IntersectionOf xs -> Map.intersection (Map.fromList xs) m
  FilterWithKey n   -> Map.filterWithKey (\k x -> (k + x) `mod` n /= 0) m
  MapMaybe n        -> Map.mapMaybe (\x -> if x `mod` n == 0 then Nothing else Just (x + 1)) m
  MapWithKey        -> Map.mapWithKey (\k x -> k - x) m
  MapKeys n         -> Map.mapKeys (`div` n) m
  Map n             -> map (+ n) m

-- | What can be seen of a map: the entries, the size, and what is found at some keys.
type Seen = ([(Int, Int)], (Int, [Maybe Int], [Maybe (Int, Int)]))

seen :: Map Int Int -> Seen
seen m = (Map.toList m, (Map.size m, map (`Map.lookup` m) probes, map (`Map.lookupLE` m) probes))
  where
    probes = [-61, -40, -7, 0, 1, 2, 33, 61]

-- | The same in the language. It also says whether the tree is as it should be, for which it
-- needs a copy of the module that exports the constructors.
program :: [[Step]] -> IO Text
program runs = do
  source <- readFile "prelude/Map.prim"
  pure $ T.unlines
    [ "import Tree (Map(..))"
    , "data Step = Insert Int Int | InsertWith Int Int | Delete Int | FromList [(Int, Int)] | FromListWith [(Int, Int)]"
    , "  | Union [(Int, Int)] | UnionTo [(Int, Int)] | UnionWith [(Int, Int)] | Difference [(Int, Int)] | Intersection [(Int, Int)]"
    , "  | IntersectionOf [(Int, Int)] | FilterWithKey Int | MapMaybe Int | MapWithKey | MapKeys Int | Map Int"
    , "apply : Map Int Int -> Step -> Map Int Int"
    , "apply m step = case step of"
    , "  Insert k x -> Tree.insert k x m"
    , "  InsertWith k x -> Tree.insertWith (-) k x m"
    , "  Delete k -> Tree.delete k m"
    , "  FromList xs -> Tree.fromList xs"
    , "  FromListWith xs -> Tree.fromListWith (-) xs"
    , "  Union xs -> Tree.union m (Tree.fromList xs)"
    , "  UnionTo xs -> Tree.union (Tree.fromList xs) m"
    , "  UnionWith xs -> Tree.unionWith (-) m (Tree.fromList xs)"
    , "  Difference xs -> Tree.difference m (Tree.fromList xs)"
    , "  Intersection xs -> Tree.intersection m (Tree.fromList xs)"
    , "  IntersectionOf xs -> Tree.intersection (Tree.fromList xs) m"
    , "  FilterWithKey n -> Tree.filterWithKey (\\k x -> (k + x) `mod` n /= 0) m"
    , "  MapMaybe n -> Tree.mapMaybe (\\x -> if x `mod` n == 0 then Nothing else Just (x + 1)) m"
    , "  MapWithKey -> Tree.mapWithKey (\\k x -> k - x) m"
    , "  MapKeys n -> Tree.mapKeys (\\k -> k `div` n) m"
    , "  Map n -> map (\\x -> x + n) m"
    , "balanced : Map k v -> Bool"
    , "balanced Tip = True"
    , "balanced (Bin n _ _ l r) = n == a + b + 1 && (a + b <= 1 || a <= 3 * b && b <= 3 * a) && balanced l && balanced r"
    , "  where"
    , "    a = Tree.size l"
    , "    b = Tree.size r"
    , "probes : [Int]"
    , "probes = [-61, -40, -7, 0, 1, 2, 33, 61]"
    , "after : Map Int Int -> [Step] -> [Map Int Int]"
    , "after _ [] = []"
    , "after m (s :: ss) = apply m s :: after (apply m s) ss"
    , "main : String"
    , "main = show (map (\\steps -> map (\\m -> (balanced m, (Tree.toList m, (Tree.size m,"
    , "  map (\\k -> Tree.lookup k m) probes, map (\\k -> Tree.lookupLE k m) probes)))) (after Tree.empty steps)) runs)"
    , "runs : [[Step]]"
    , "runs = " <> show runs
    , T.replace "module Map\n  ( Map," "module Tree\n  ( Map(..)," source ]

prop_map :: Property
prop_map = withMaxSuccess 3 . forAll (vectorOf 40 (choose (1, 15) >>= \n -> vectorOf n genStep)) $ \runs ->
  ioProperty $ do
    shown <- program runs >>= runMain
    pure $ case readMaybe . T.unpack =<< (readMaybe . T.unpack =<< rightToMaybe shown :: Maybe Text) of
      Nothing    -> counterexample (cs (T.take 2000 (either identity identity shown))) (property False)
      Just found -> found === [ map ((,) True . seen) (drop 1 (scanl apply Map.empty steps)) | steps <- runs ]

spec_map :: Spec
spec_map = describe "Map and Set" $ do
  it "are modules to import" $
    [ "import Map (Map)", "import Set (Set)", "ages : Map String Int", "ages = Map.insert \"Ann\" 41 (Map.singleton \"Bob\" 3)"
    , "names : Set String", "names = Set.keysOf ages"
    , "main = show (Map.lookup \"Bob\" ages, Set.member \"Ann\" names, ages, Just names)" ]
      `gives` "(Just 3, True, Map.fromList [(\"Ann\", 41), (\"Bob\", 3)], Just (Set.fromList [\"Ann\", \"Bob\"]))"

  it "can be used without the other, and by a module that isn't the program" $ do
    [ "import Set", "main = show (Set.toList (Set.fromList [3, 1, 2, 1]))" ] `gives` "[1, 2, 3]"
    [ "import A", "main = show A.x", "module A (x) where", "import Map as M", "x = M.size (M.fromList [(1, 2)])" ] `gives` "1"

  it "are equal if they have the same in them, however they were made" $
    [ "import Map", "import Set", "up = Set.fromList [1, 2, 3, 4, 5, 6, 7]", "down = Set.fromList [7, 6, 5, 4, 3, 2, 1]"
    , "main = show (up == down, up == Set.delete 3 down, Map.fromList [(1, 2)] == Map.fromList [(1, 3)])" ] `gives` "(True, False, False)"

  it "has the operations of sets" $
    [ "import Map", "import Set", "a = Set.fromList [1, 2, 3, 4]", "b = Set.insert 5 (Set.fromList [3, 4])"
    , "m = Set.toMap (\\k -> k * k) a"
    , "main = show ([Set.union a b, Set.difference a b, Set.intersection a b, Set.filter (\\x -> x > 2) a, Set.empty, Set.singleton 1],"
    , "  [Set.restrictKeys m b, Set.withoutKeys m b], (Set.size b, Set.null b, Set.notMember 5 b))" ]
      `gives` ("([Set.fromList [1, 2, 3, 4, 5], Set.fromList [1, 2], Set.fromList [3, 4], Set.fromList [3, 4], Set.fromList [], Set.fromList [1]], "
        <> "[Map.fromList [(3, 9), (4, 16)], Map.fromList [(1, 1), (2, 4)]], (3, False, False))")

  it "keep their constructors to themselves" $ do
    [ "import Map (Map(..))", "main = 1" ] `rejected` "the module 'Map' exports no constructors of 'Map'"
    [ "import Set", "main = Set.Set" ] `rejected` "the module 'Set' exports no 'Set'"

  it "can't be replaced by one of the program's" $
    [ "main = 1", "module Set () where" ] `rejected` "there is already a module 'Set', which comes with the compiler"

  it "copes with many keys and with counting in the stack of a browser" $ do
    r <- runMainInStack 1 $ T.unlines
      [ "import Map", "import Set", "upTo : Int -> [Int] -> [Int]", "upTo n xs = if n == 0 then xs else upTo (n - 1) (n :: xs)"
      , "ns = upTo 20000 []", "ups = Map.fromList (map (\\n -> (n, n)) ns)"
      , "main = show ((Map.size ups, Map.size (Map.union ups (Map.mapKeys (\\k -> k + 10000) ups)), foldl (+) 0 (Map.elems ups)),"
      , "  (Map.lookup 1 (Map.fromListWith (+) (map (\\_ -> (1, 1)) ns)), Set.size (Set.fromList (map (\\n -> 0 - n) ns)),"
      , "  ups == map (\\x -> x) ups))" ]
    r `shouldBe` Right (show ("((20000, 30000, 200010000), (Just 20000, 20000, True))" :: Text))
  where
    gives ls expected = do
      r <- runMain (T.unlines ls)
      (readMaybe . T.unpack =<< rightToMaybe r) `shouldBe` Just (expected :: Text)
    rejected ls message = runMain (T.unlines ls) >>= (`shouldSatisfy` either (message `T.isInfixOf`) (const False))
