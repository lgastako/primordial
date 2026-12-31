{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Programs for testing type checkers. Every expression is made for a type, so most programs are right, and
-- 'spoiled' then makes a mistake in one.
module Primordial.SelfHosted.Typed
  ( acrossModules
  , classBasis
  , cornerPrograms
  , genRunnable
  , genTyped
  , misplaced
  , newConstructors
  , runnableCorners
  , spoiled
  , withOlder
  ) where

import Primordial.Prelude hiding ( Any, bool, list )

import Test.QuickCheck ( Gen
                       , choose
                       , elements
                       , frequency
                       , shuffle
                       , sublistOf
                       , vectorOf
                       )

import qualified Data.Char       as C
import qualified Data.Map.Strict as Map
import qualified Data.Text       as T

-- * Types

data Ty
  = Con Text [Ty]          -- ^ also @[]@, and tuples, which are called @(,)@
  | Ty :-> Ty
  | Var Text               -- ^ a variable of the signature around it
  | Any Text               -- ^ one that a definition can be used with any type for
  | Io Row Ty
  deriving (Eq, Show)

infixr 5 :->

-- | Effects, and a variable for more of them, which can be one like 'Any'.
data Row = Row [Text] (Maybe (Bool, Text))
  deriving (Eq, Show)

int, char, string, bool :: Ty
int    = Con "Int" []
char   = Con "Char" []
string = Con "String" []
bool   = Con "Bool" []

list :: Ty -> Ty
list t = Con "[]" [t]

written :: Ty -> Text
written = \case
  a :-> b         -> atom a <> " -> " <> written b
  t               -> top t
  where
    top = \case
      Con "[]" [t]  -> "[" <> written t <> "]"
      Con "(,)" ts  -> "(" <> T.intercalate ", " (map written ts) <> ")"
      Con c []      -> c
      Con c ts      -> T.unwords (c : map atom ts)
      Io r t        -> "Io " <> row r <> " " <> atom t
      Var v         -> v
      Any v         -> v
      t             -> atom t
    atom t = case t of
      Con c (_ : _) | c `notElem` ["[]", "(,)"] -> "(" <> top t <> ")"
      Io _ _        -> "(" <> top t <> ")"
      _ :-> _       -> "(" <> written t <> ")"
      _             -> top t
    row = \case
      Row [] (Just (_, v)) -> v
      Row ls v             -> "{" <> T.intercalate ", " ls <> maybe "" ((" | " <>) . snd) v <> "}"

-- | Whether there is an instance. These variables come with a constraint: s for @Show@, e for @Eq@ and o for @Ord@.
satisfies :: Text -> Ty -> Bool
satisfies cls = \case
  Con c ts -> c `elem` ["Int", "Char", "String", "Bool", "()", "[]", "(,)", "Opt", "Tree", "Pair", "Point", "Order"] && all (satisfies cls) ts
  Var v    -> cls `elem` classesOf v
  _        -> False

classesOf :: Text -> [Text]
classesOf = \case
  "s" -> ["Show"]
  "e" -> ["Eq"]
  "o" -> ["Ord", "Eq"]
  _   -> []

-- | What the variables of a type have to be for it to be another one.
matching :: Ty -> Ty -> Maybe (Map Text (Either Row Ty))
matching = \this that -> execStateT (go this that) Map.empty
  where
    go this that = case (this, that) of
      (Any v, t) | all (`satisfies` t) (classesOf v) -> bind v (Right t)
      (a :-> b, c :-> d)        -> go a c >> go b d
      (Con c ts, Con d us) | c == d, length ts == length us -> traverse_ (uncurry go) (zip ts us)
      (Io r a, Io q b)          -> rows r q >> go a b
      (Var v, Var w) | v == w   -> pass
      _                         -> lift Nothing
    rows (Row [] (Just (True, v))) q = bind v (Left q)
    -- One with fewer effects can be used where there are more.
    rows (Row ls Nothing) (Row ms _) | all (`elem` ms) ls = pass
    rows r q | r == q                = pass
    rows _ _                         = lift Nothing
    bind v x = gets (Map.lookup v) >>= \case
      Just y | x /= y -> lift Nothing
      _               -> modify (Map.insert v x)

replaced :: Map Text (Either Row Ty) -> Ty -> Ty
replaced m = \case
  Any v    -> either (const int) identity (Map.findWithDefault (Right int) v m)
  a :-> b  -> replaced m a :-> replaced m b
  Con c ts -> Con c (map (replaced m) ts)
  Io r t   -> Io (row r) (replaced m t)
  Var v    -> Var v
  where
    row = \case
      Row [] (Just (True, v)) -> either identity (const (Row [] Nothing)) (Map.findWithDefault (Left (Row ["Con"] Nothing)) v m)
      r                       -> r

-- | A type to use, with some variables that are in scope.
genTy :: [Text] -> Int -> Gen Ty
genTy vs n
  | n <= 0    = frequency ([ (6, elements [int, int, char, string, bool]), (1, elements [Con "Point" [], Con "()" []]) ] <> [ (6, Var <$> elements vs) | not (null vs) ])
  | otherwise = frequency
      [ (4, genTy vs 0), (2, list <$> sub), (2, (\a b -> Con "(,)" [a, b]) <$> sub <*> sub), (3, (:->) <$> sub <*> sub)
      , (2, (\c t -> Con c [t]) <$> elements ["Opt", "Tree"] <*> sub), (1, (\a b -> Con "Pair" [a, b]) <$> sub <*> sub)
      , (1, (\t -> Con "Wrap" [Con "Opt" [], t]) <$> sub)
      , (3, Io <$> genRow <*> sub) ]
  where
    sub    = genTy vs (n - 1)
    genRow = Row <$> elements [["Con"], ["Con"], ["Con", "Db"], ["Db"], []] <*> pure Nothing

-- * Definitions

-- | What can be used, with its type.
type Known = [(Text, Ty)]

-- | Classes, with the names that they have in the prelude, so that deriving and @do@ work.
classes :: ([Text], Known)
classes =
  ( [ "module Prelude (Opt) where"
    , "class Eq a where", "  (==), (/=) : a -> a -> Bool", "  a /= b = not (a == b)"
    , "data Ordering = LT | EQ | GT deriving (Eq, Show)"
    , "class Eq a => Ord a where", "  compare : a -> a -> Ordering", "  (<) : a -> a -> Bool", "  a < b = compare a b == LT"
    , "class Show a where", "  show, showArg : a -> String", "  showArg = show"
    , "class Semigroup a where", "  (<>) : a -> a -> a"
    , "class Functor f where", "  map : (a -> b) -> f a -> f b"
    , "class Functor f => Pointed f where", "  pure : a -> f a"
    , "class Pointed f => Applicative f where", "  (<*>) : f (a -> b) -> f a -> f b"
    , "class Applicative m => Monad m where", "  (>>=) : m a -> (a -> m b) -> m b"
    , "instance Eq Int where", "  (==) = primEq", "  (/=) = primNe", "instance Ord Int where", "  compare a b = if primLt a b then LT else if primEq a b then EQ else GT"
    , "  (<) = primLt", "instance Show Int where", "  show _ = \"1\""
    , "instance Eq Char where", "  (==) = primEq", "instance Ord Char where", "  compare a b = compare (ord a) (ord b)", "instance Show Char where", "  show _ = \"c\""
    , "instance Eq String where", "  (==) = primEq", "instance Ord String where", "  compare a b = LT", "instance Show String where", "  show s = s"
    , "instance Semigroup String where", "  (<>) = primStrAppend"
    , "instance Eq Bool where", "  (==) = primEq", "instance Ord Bool where", "  compare a b = EQ", "instance Show Bool where", "  show b = if b then \"y\" else \"n\""
    , "instance Eq () where", "  _ == _ = True", "instance Ord () where", "  compare _ _ = EQ", "instance Show () where", "  show _ = \"\""
    , "instance (Eq a, Eq b) => Eq (a, b) where", "  (a, b) == (c, d) = a == c && b == d", "instance (Ord a, Ord b) => Ord (a, b) where", "  compare (a, b) (c, d) = if a == c then compare b d else compare a c"
    , "instance (Show a, Show b) => Show (a, b) where", "  show (a, b) = show a <> show b"
    , "instance Eq a => Eq [a] where", "  [] == [] = True", "  (x :: xs) == (y :: ys) = x == y && xs == ys", "  _ == _ = False"
    , "instance Ord a => Ord [a] where", "  compare (x :: xs) (y :: ys) = if x == y then compare xs ys else compare x y", "  compare _ _ = EQ"
    , "instance Show a => Show [a] where", "  show xs = case xs of", "    [] -> \"\"", "    x :: rest -> showArg x <> show rest"
    , "(&&) : Bool -> Bool -> Bool", "a && b = if a then b else False", "f $ x = f x", "otherwise = True", "not b = if b then False else True" ] <> monads <>
    [ "infix 4 ==, <, /=", "infixr 6 <>", "infixr 3 &&", "infixl 1 >>=", "infixl 4 <*>", "infixr 0 $" ]
  , [ ("show", s :-> string), ("show", s :-> string), ("showArg", s :-> string), ("(<>)", string :-> string :-> string), ("(==)", e :-> e :-> bool), ("(/=)", e :-> e :-> bool)
    , ("(<)", o :-> o :-> bool), ("compare", o :-> o :-> Con "Ordering" []), ("compare", o :-> o :-> Con "Ordering" []), ("LT", Con "Ordering" [])
    , ("map", (a :-> b) :-> Con "Opt" [a] :-> Con "Opt" [b]), ("map", (a :-> b) :-> Io r a :-> Io r b), ("pure", a :-> Con "Opt" [a]), ("pure", a :-> Io r a)
    , ("(<*>)", Io r (a :-> b) :-> Io r a :-> Io r b), ("(>>=)", Con "Opt" [a] :-> (a :-> Con "Opt" [b]) :-> Con "Opt" [b])
    , ("forAll", (a :-> Io r b) :-> list a :-> Io r (list b)), ("forAll", (a :-> Con "Opt" [b]) :-> list a :-> Con "Opt" [list b])
    , ("forAll2", (a :-> Io r b) :-> list a :-> Io r (Con "()" [])) ] )
  where
    (a, b)    = (Any "a", Any "b")
    (s, e, o) = (Any "s", Any "e", Any "o")
    r         = Row [] (Just (True, "r"))

-- | Instances for types of 'basis', and functions for every monad.
monads :: [Text]
monads =
  [ "instance Functor Opt where", "  map f o = case o of", "    None -> None", "    Some x -> Some (f x)", "instance Pointed Opt where", "  pure = Some"
  , "instance Applicative Opt where", "  f <*> x = f >>= \\g -> map g x", "instance Monad Opt where", "  o >>= f = case o of", "    None -> None", "    Some x -> f x"
  , "instance Functor (Io r) where", "  map f m = chain m (\\x -> Ret (f x))", "instance Pointed (Io r) where", "  pure = Ret"
  , "instance Applicative (Io r) where", "  f <*> x = f >>= \\g -> map g x", "instance Monad (Io r) where", "  (>>=) = chain"
  , "forAll f xs = case xs of", "  [] -> pure []", "  x :: rest -> do", "    y <- f x", "    ys <- forAll f rest", "    pure (y :: ys)"
  , "forAll2 : Monad m => (a -> m b) -> [a] -> m ()", "forAll2 f xs = case xs of", "  [] -> pure ()", "  x :: rest -> do", "    _ <- f x", "    forAll2 f rest" ]

-- | What programs with classes begin with.
classBasis :: Text
classBasis = T.unlines (fst (basisWith True))

-- | What every program begins with, and its types.
basisWith :: Bool -> ([Text], Known)
basisWith withClasses
  | withClasses = (fst classes <> map derived (fst basis), snd classes <> snd basis)
  | otherwise   = basis

-- | Lines of 'basis' with instances for its types.
derived :: Text -> Text
derived l
  | any (`T.isPrefixOf` l) ["data Opt", "data Tree", "data Pair", "data Point"] = l <> " deriving (Eq, Ord, Show)"
  | otherwise = l

basis :: ([Text], Known)
basis =
  ( [ "data Opt a = None | Some a"
    , "data Tree a = Leaf | Node (Tree a) a (Tree a)"
    , "data Pair a b = Pair { one : a, two : b }"
    , "data Point = Point { one : Int, name : String }"
    , "data Con = Con", "data Db = Db"
    , "data Io {r} a = Ret a | Act Int (Int -> Io r a)"
    , "data Wrap f a = Wrap (f a) Int"
    , "type Fn a b = a -> b", "type Both a = Pair a a", "type Program = Io {Con, Db}"
    , "anything : a", "anything = anything"
    , "say : Int -> Io {Con} ()", "say n = Act n (\\_ -> Ret ())"
    , "query : String -> Io {Db} [Int]", "query _ = Act 1 (\\n -> Ret [n])"
    , "chain : Io r a -> (a -> Io r b) -> Io r b", "chain (Ret x) f = f x", "chain (Act n k) f = Act n (\\i -> chain (k i) f)"
    , "each f xs = case xs of", "  [] -> []", "  x :: rest -> f x :: each f rest"
    , "same x = x", "apply f x = f x"
    , "fromOpt : a -> Opt a -> a", "fromOpt d o = case o of", "  None -> d", "  Some x -> x" ]
  , [ ("anything", a), ("None", opt a), ("Some", a :-> opt a), ("Leaf", tree a), ("Node", tree a :-> a :-> tree a :-> tree a)
    , ("Pair", a :-> b :-> Con "Pair" [a, b]), ("Point", int :-> string :-> Con "Point" []), ("()", Con "()" [])
    , ("Ret", a :-> Io r a), ("Act", int :-> (int :-> Io r a) :-> Io r a), ("Wrap", opt a :-> int :-> Con "Wrap" [Con "Opt" [], a])
    , ("say", int :-> Io (Row ["Con"] Nothing) (Con "()" [])), ("query", string :-> Io (Row ["Db"] Nothing) (list int))
    , ("chain", Io r a :-> (a :-> Io r b) :-> Io r b), ("chain", Io r a :-> (a :-> Io r b) :-> Io r b)
    , ("each", (a :-> b) :-> list a :-> list b), ("same", a :-> a), ("apply", (a :-> b) :-> a :-> b), ("fromOpt", a :-> opt a :-> a)
    , ("True", bool), ("False", bool), ("not", bool :-> bool), ("ord", char :-> int), ("(++)", list a :-> list a :-> list a)
    , ("negate", int :-> int), ("(.)", (b :-> Any "c") :-> (a :-> b) :-> a :-> Any "c") ] )
  where
    (a, b) = (Any "a", Any "b")
    r      = Row [] (Just (True, "r"))
    opt t  = Con "Opt" [t]
    tree t = Con "Tree" [t]

-- | Each of the 'corners' as a program.
cornerPrograms :: [Text]
cornerPrograms = map (T.unlines . (fst basis <>)) corners <> map (T.unlines . (fst (basisWith True) <>)) (corners <> classCorners)

-- | The same for the real prelude. What they call @g@ is their @main@.
runnableCorners :: [Text]
runnableCorners = [ T.unlines (map derived (fst basis) <> monads <> c <> [ "main = g" | any (`elem` ["g", "g:"]) (concatMap (take 1 . T.words) c) ]) | c <- corners <> classCorners <> values ]
  where
    values =
      [ [ "g = (show (p, r), [p == r, p == p, p /= r], [p < r, r < p, p <= p, p >= r], compare (Node Leaf p Leaf) Leaf)", "p = Point 1 \"p\"", "r = Point 1 \"q\"" ]
      , [ "g = [f 0, f 1, f 5, -7 `div` 2, -7 + 2 * 3, 7 `mod` (-2), 1 - 2 - 3]", "f x | x < 1 = 1", "    | x == 1 = 2", "    | otherwise = -x" ]
      , [ "class C a where", "  c : Eq b => b -> a -> String", "instance C Int where", "  c b n = if b == b then show n else \"\"", "instance (C a, Show a) => C [a] where", "  c b xs = case xs of", "    x :: _ -> c b x <> show x", "    [] -> \"\"", "g = c 'c' [1]" ]
      , [ "g = both 1 'c'", "both x y = (show x <> show y, x == x, y < y)", "other = both 'c' 1" ]
      , [ "g = (h 1, h 'c')", "h x = let pair y = (x, y) in (pair 1, pair 'c')" ], [ "f x = let y = [x] in (y == [1], y)", "g = f 1" ]
      , [ "f x | x < 1 = 1", "    | x >= 1 = 2", "g = f 1" ], [ "g = show [Some (-1), None]", "h = Some -1" ] ]

-- | A program with some definitions, perhaps with type classes.
genTyped :: Bool -> Gen Text
genTyped withClasses = do
  n    <- choose (1, 4 :: Int)
  sigs <- for [1 .. n] $ \i -> do
    vs     <- sublistOf (["a", "b"] <> (if withClasses then ["s", "e", "o"] else []))
    t      <- choose (0, 2) >>= \k -> foldr (:->) <$> genTy vs 2 <*> vectorOf k (genTy vs 2)
    signed <- frequency [(2, pure True), (1, pure False)]
    pure ("f" <> show i, t, signed)
  let known = [ (f, open t) | (f, t, _) <- sigs ] <> snd (basisWith withClasses)
  defs <- for sigs $ \(f, t, signed) ->
    ([ f <> " : " <> context t <> written t | signed ] <>) <$> genDefinition 3 "" known f t
  more <- frequency [(3, pure []), (1, elements corners), (if withClasses then 2 else 0, elements classCorners)]
  pure (blocks (T.unlines (fst (basisWith withClasses) <> concat defs <> more)))
  where
    context t = case [ c <> " " <> v | (v, c) <- [("s", "Show"), ("e", "Eq"), ("o", "Ord")], v `elem` variables t ] of
      []  -> ""
      [c] -> c <> " => "
      several -> "(" <> T.intercalate ", " several <> ") => "
    variables = \case
      Var v    -> [v]
      s :-> t  -> variables s <> variables t
      Con _ ts -> concatMap variables ts
      Io _ t   -> variables t
      Any _    -> []
    open = \case
      Var v    -> Any v
      s :-> t  -> open s :-> open t
      Con c ts -> Con c (map open ts)
      Io r t   -> Io r (open t)
      Any v    -> Any v

-- | A whole program for the real prelude, which can be run: its @main@ shows some values. It comes to an end, because no definition refers
-- to itself or to a later one. Now and then it is wrong, because a name hides another one.
genRunnable :: Gen Text
genRunnable = do
  n     <- choose (1, 4 :: Int)
  (known, defs) <- foldM definition (total : filter ((/= "anything") . fst) (snd (basisWith True)), []) [1 .. n]
  shown <- vectorOf 4 (genData 2 >>= \t -> (\e -> "show (" <> e <> " : " <> written t <> ")") <$> expr 4 known t)
  pure (blocks (T.unlines (map derived (fst basis) <> monads <> defs <> ["main = [" <> T.intercalate ", " shown <> "]"])))
  where
    definition (known, defs) i = do
      t <- choose (0, 2) >>= \k -> foldr (:->) <$> genTy [] 2 <*> vectorOf k (genTy [] 2)
      let f = "f" <> show i
      signed <- frequency [(2, pure True), (1, pure False)]
      ls     <- genDefinition 3 "" known f t
      pure ((f, t) : known, defs <> [ f <> " : " <> written t | signed ] <> ls)

-- | A type whose values can be shown.
genData :: Int -> Gen Ty
genData n
  | n <= 0    = elements [int, char, string, bool, Con "Point" []]
  | otherwise = frequency [ (3, genData 0), (2, list <$> sub), (2, (\c t -> Con c [t]) <$> elements ["Opt", "Tree"] <*> sub), (3, (\c a b -> Con c [a, b]) <$> elements ["(,)", "Pair"] <*> sub <*> sub) ]
  where
    sub = genData (n - 1)

-- | Definitions to go with those of every program, for what random ones hardly ever have in them. Some are wrong.
corners :: [[Text]]
corners =
  [ ["data D1 a = D1 (a Int) (D1 a)", "d1 : D1 Opt -> Opt Int", "d1 (D1 x _) = x"], ["data D2 f {r} = D2 (f r)", "d2 (D2 x) = x"]
  , ["data D3 a = D3 (a Int) a"], ["data D4 = D4 (Io Int ())"], ["data D5 r = D5 (Io {Con | r} r)"], ["data D6 = D6 (Tree Con Db) Opt"]
  , ["type T1 = Io {Opt} ()"], ["type T2 a = Pair a", "t2 : T2 Int Int", "t2 = Pair 1 2", "t3 : T2 Int", "t3 = anything"], ["type T4 = Program ()", "t4 : T4", "t4 = say 1"]
  , ["type T5 = Program", "t5 : T5 Int Int", "t5 = say 1"], ["t6 : Fn Int", "t6 = anything"], ["t7 : a Int -> a", "t7 = anything"], ["t8 : Io a a", "t8 = anything"]
  , ["t9 : Pair (Opt) (Io {Con} ())", "t9 = anything"], ["t10 : Wrap Pair Int", "t10 = anything"], ["t11 : Wrap Int Int", "t11 = anything"], ["t12 : Con", "t12 = anything"]
  , ["t13 : {Con}", "t13 = anything"], ["t14 : Io {Con | r} r -> Int", "t14 = anything"], ["t15 : Io Con ()", "t15 = anything"], ["t16 : Opt {Con}", "t16 = anything"]
  , ["data D7 a = D7 (D7 {Con})", "t17 : D7 {Con}", "t17 = anything"], ["t18 : Wrap (Io {Con}) Int -> Wrap Program Int", "t18 x = x"], ["t19 : Wrap Io Int", "t19 = anything"]
  , ["g x = x.one", "h x = (x.one, x.two)", "k x = x.name <+> x.one", "a <+> b = a"], ["g x = let y = x.one in fromOpt x (Some (Point 1 \"\"))"], ["g x = x { one = 1 }", "h = (g (Pair 1 2)).two"]
  , ["g = (same).one", "h = \\p -> (p.two, (fromOpt p None) { one = 'c' })"], ["g (Point { one = x }) = x", "h (Pair x _) = x"], ["g x = x x", "h = h 1", "k y = [y, [y]]"]
  , ["g : (a -> Int) -> Int", "g f = f 1"], ["g : a -> b -> a", "g x y = y"], ["g x = (\\y -> (y : a)) x"], ["g : Io r a -> Io {Con} a", "g m = m", "h : Io {Con | r} a -> Io {Db | r} a", "h m = m"]
  , ["g : Io r a -> Io {} a", "g m = m", "h : Io {Con | r} a -> Io {Con} a", "h m = m", "k : (Io r a -> Int) -> Io {} a -> Int", "k f = f", "l : Io {} a -> Io r a", "l m = m"]
  , ["g m = chain (say 1) (\\_ -> chain m (\\_ -> query \"\"))", "h : Io {Con} ()", "h = g (say 2)"], ["g f = chain (f 1) (\\x -> chain (f x) (\\y -> f (x + y)))"]
  , ["g = \\case", "  Some y | y == 1 -> 1", "  None -> 2", "h = \\case", "  Point { one = x } -> x", "k y = \\case", "  1 -> y", "  x -> x + 1", "l = \\case", "  1 -> \\case", "    'c' -> 1", "    _ -> 2", "  _ -> \\_ -> 3"]
  , ["g x = \\case", "  'c' -> x", "  _ -> x + 1", "h x y z = \\case", "  Some _ -> (x, y, z)", "  None -> (x + 1, not y, [z, 1])"]
  , ["g = \\case", "  1 -> 2", "  'c' -> 3", "h x = \\case", "  Pair y _ -> x y", "l = 1 (\\case", "  _ -> 1)"]
  , ["g m = chain m (\\case", "  1 -> say 1", "  _ -> query \"\")", "h : Io {Con, Db} ()", "h = chain (query \"\") (\\case", "  [] -> say 1", "  _ -> Ret ())"]
  , ["even n = if n == 0 then True else odd (n - 1)", "odd n = if n == 0 then False else even (n - 1)", "g = (even 1, odd 'c')"]
  , ["g : Int -> a", "g n = h n", "h n = g (n + 1)", "k = h"], ["g x y | x = 1", "      | y = \"\"", "      | otherwise = 2"]
  -- What depends on what
  , ["g = let a = \\b -> b", "        b = a 1", "    in (a 'c', b)"], ["g = let a = (Pair 1 2) { two = b }", "        b = 3", "    in a"]
  -- After an error
  , ["g x = x", "  where", "    y : Int", "    y = 'c'", "h = (g 1, g 'c')"], ["g x = [x.one 'c', (\\(Point _ _) -> 1) x, 1 1]", "h = 1"]
  , ["a = 1 1", "g x = x.one"], ["type T20 = Con Int", "g : T20", "g = anything", "h : T20 -> T20", "h x = x"]
  -- Levels
  , ["g f = let h y = f y in (h 1, h 'c')"], ["g f = let h y = chain (f y) (\\_ -> say 1) in chain (h 1) (\\_ -> query \"\")"]
  , ["g p = let h y = (p.one, y) in (h 1, h 'c', (\\(Point _ _) -> 1) p)"]
  , ["g " <> several " " <> " = [" <> several ", " <> "]", "h " <> several " " <> " = Some (\\z -> " <> T.intercalate " (" [ "Pair x" <> show i | i <- [1 .. 30 :: Int] ] <> " z" <> T.replicate 29 ")" <> ")"]
  -- What the type of a value decides
  , ["g x y = (x.one 'c', y.one 'd', (\\(Point _ _) (Point _ _) -> 1) x y)"], ["g y x = (y.one, [y, x.one], (\\(Pair (Point _ _) _) -> 1) x)"]
  -- Rows, opened and not
  , ["g = [\\a b -> say 1, \\a b -> store]", store, "store = anything"], ["g = fromOpt anything (Some say)"], ["g b = if b then say 1 else store", store, "store = anything"]
  , ["g = (say 1, store)", store, "store = anything"], ["g : m a -> (a -> m b) -> m b", "g = anything", "h = g (say 1) (\\_ -> query \"\")"]
  , ["g : (Io {Con, Db} () -> Int) -> Int", "g f = 1", "h : Io {Con} () -> Int", "h _ = 1", "k = g h"]
  , ["g : (Io {Con | r} a -> Int) -> Io r a -> Int", "g = anything", "h : Io {Con, Db} () -> Int", "h _ = 1", "k = g h"]
  , ["g : (Io r a, Io {Con | r} a) -> Int", "g = anything", "h x = g (x, x)"], ["g : Io {Con | r} a -> Io {Db | r} a -> r2", "g = anything", "h x = g x x"]
  , ["o : Opt (Io {Con} ())", "o = anything", "g = fromOpt anything o", "h : Opt a -> [a]", "h = anything", "k = h o"], ["g f = f (say 1)", "h f = [f say, f 1]"]
  , ["p : (Int, Io {Con} ())", "p = anything", "h : (Int, Io {Con, Db} ()) -> Int", "h _ = 1", "k = h p"]
  -- Constructors that variables stand for
  , ["g : f a b -> f a b -> Int", "g = anything", "h = g (say 1) (say 2)"], ["g : f a b -> f a b -> Int", "g = anything", "h : Io {Con} () -> Int", "h _ = 1", "k x = (g x x, h x)"]
  , ["g : f a -> Int", "g = anything", "h = (g (Wrap (Some 1) 1), g (Pair 1 2), g (say 1))"]
  -- Which types are covariant
  , ["data U a = U (a -> Int)", "data V a = V (U a)", "g : V (Io {Con} ())", "g = anything", "h : V (Io {Con, Db} ()) -> Int", "h _ = 1", "k = h g"]
  , ["data U a = U ((a -> Int) -> Int) (Opt a, [a])", "g : U (Io {Con} ())", "g = anything", "h : U (Io {Con, Db} ()) -> Int", "h _ = 1", "k = h g"]
  -- Matches that don't cover everything
  , ["g x | x == 1 = 1", "g2 b | b = 1", "h x", "  | x == 1 = 1", "  | x == 2 = 2", "k x | True = 1", "l x = case x of", "  Some y | y == 1 -> 1", "  None -> 2", "m x | x = 1", "    | otherwise = 2", "    | x = 3"]
  , ["data Q = Q1 | Q2 | Q3 Q", "g x y = case (x, y) of", "  (Q1, Q1) -> 1", "  (Q2, Q1) -> 1", "  (Q3 _, Q1) -> 1", "h xs = case xs of", "  [] -> 1", "  None :: _ -> 2", "k Q1 (Q3 Q1) 1 = 1", "l (Q3 (Q3 _)) = 1", "l Q2 = 1", "l (Q3 Q1) = 1"]
  , ["g : Con -> Tree Con -> Int", "g x (Node Leaf y t) = 1", "g x Leaf = 1", "h (Point { one = 1 }) = 1", "k = \\[x, y] (Some z) -> x + z", "l = [\\1 -> 1, \\x@None -> 2]"]
  ]
  where
    several between = T.intercalate between [ "x" <> show i | i <- [1 .. 30 :: Int] ]
    store        = "store : Io {Db} ()"

-- | Definitions for programs with classes, in which something is unusual or wrong.
classCorners :: [[Text]]
classCorners =
  -- Classes
  [ ["class Up a => Down a where", "  down : a", "class Down a => Up a where", "  up : a", "instance Up Int where", "  up = 1", "instance Down Int where", "  down = 2", "g : Up a => a", "g = up"]
  , ["class C a where", "  c : a -> Int", "  d : Functor b => a -> b", "  d = 1"], ["class C r where", "  c : Io r ()"]
  , ["class C f where", "  c : f a -> Int", "  d : f -> Int"], ["class C f where", "  c : f a -> Int", "instance C Opt where", "  c _ = 1", "instance C Int where", "  c _ = 1", "instance C Pair where", "  c _ = 1", "instance C (Pair a) where", "  c _ = 2", "g x = c (Pair 1 x)"]
  , ["class C a where", "  c : a -> Int", "  c x = 'c'", "  e : a -> Int", "  e x = c x + d x", "  d : a -> Int", "instance C Int where", "  e = c", "instance C Char where", "  d _ = 1"]
  , ["class C a where", "  c : Show b => b -> a -> String", "  c b _ = show b", "  c2 : b -> a -> String", "  c2 b _ = show b", "instance C Int where", "  c b n = show b <> show n", "instance C Char where", "  c b n = show (n < 'c')", "instance C a => C [a] where", "  c b (x :: _) = c b x <> show b"]
  , ["class C a where", "  c : b -> a -> b", "instance C (Opt b) where", "  c x _ = x", "instance C (Pair b a) where", "  c x (Pair y _) = y", "g = (c 1 None, c 'c' (Some 1))"]
  , ["class (Eq a, Show a) => C a where", "  c : a", "instance C Int where", "  c = 1", "instance C (Int -> Int) where", "  c = same", "instance Show a => C [a] where", "  c = []", "g : C a => a -> String", "g x = if x == c then show x else \"\"", "h x = if x == c then show x else \"\""]
  , ["class C a where", "  c, d : a", "instance C Int where", "  c = d", "  f = 1", "  d = 'c'", "  g = 1", "instance C Char where", "  h = 1"]
  , ["class C a where", "  c : a", "instance C Int where", "  c = one2", "one2 = 1", "g : Int", "g = c", "h = c", "k = (c : a)", "l = (c : Int)", "m : C a => a", "m = c"]
  -- Instances
  , ["instance Eq Point where", "  a == b = True", "instance Eq (Opt Int) where", "  a == b = True", "instance Eq (Pair a a) where", "  a == b = True", "instance Eq Pair where", "  a == b = True"]
  , ["instance Show (Int -> a) where", "  show _ = \"\"", "instance Show (Both a) where", "  show _ = \"\"", "instance Show a where", "  show _ = \"\"", "instance Show (a, b, c) where", "  show (a, _, _) = show a"]
  , ["instance Eq Con where", "  a == b = True", "instance Ord Db where", "  compare a b = EQ", "instance Eq Con where", "  a == b = False", "g = Con < Con"]
  , ["instance Show b => Show (Wrap a b) where", "  show _ = \"\"", "instance Functor a => Show (Io a b) where", "  show _ = \"\"", "g = show (Wrap (Some 1) 1)", "instance Eq a => Show (Tree a) where", "  show _ = \"\""]
  , ["instance Functor (Pair a) where", "  map f (Pair x y) = Pair x (f y)", "instance Functor Pair where", "  map f x = x", "instance Functor (Wrap Opt) where", "  map f x = x", "g = map not (Pair 1 True)", "h = (map not (Pair True 1)).two"]
  -- Deriving
  , ["data D1 a = D1 (D2 a) | D1b deriving (Show, Eq)", "data D2 a = D2 a (D1 a) deriving (Eq, Show)", "g = show (D1 (D2 1 D1b))", "h = show (D1 (D2 same D1b))"]
  , ["data D3 a b = D3 a deriving (Eq, Ord, Show)", "g = D3 1 == D3 1", "h x = show (D3 x)", "k : D3 Int b -> String", "k x = show x"], ["data D5 = D5 (Int -> Int) deriving (Eq, Show)", "data D6 = D6 | D6b | D6c deriving (Ord)"]
  , ["data D7 f = D7 (f Int) deriving (Eq)"], ["data D8 = Int :+: Int | D8b Int D8 | D8c deriving (Eq, Ord, Show)", "data D8d = D8d { up : Int, down : Opt D8 } deriving (Ord, Show, Eq)", "data D9 = D9 Con deriving (Show)", "g = show (D9 Con)"], ["data D10 a = D10 (Pair a (Opt (Tree a))) deriving (Functor, Show, Monad)"]
  , ["data D11 a b = D11 (D12 b a) deriving (Show)", "data D12 a b = D12 a (D11 a Int) deriving (Show)", "g x y = show (D12 x (D11 y))"]
  , ["data D13 a b = D13 a deriving (Show)", "data D14 a b = D14 (D13 a b) deriving (Show)", "g x = show (D14 (D13 x))", "h : D14 Int (Int -> Int) -> String", "h x = show x"]
  -- Constraints
  , ["g x y = if x < y then show x else if x == y then \"\" else show (x, y)", "h : (Show a, Eq a) => a -> String", "h x = g x x"], ["g : Eq a => a -> a -> Bool", "g x y = x < y", "h : Ord a => a -> a -> Bool", "h x y = x == y", "k : a -> String", "k x = show [x]"]
  , ["g n x = if n == 0 then show x else h (n - 1) x x", "h n x y = if x == y then g n x else g n y", "k = (g 1 2, h 1 'c' 'd', h 1 same same)"], ["g = show", "h = g 1"], ["g = show"], ["g = show", "h = (g 1, g 'c')"], ["g x = show (x : a)", "h x = (show : Int -> String) x", "k = (\\x -> x == x : Eq a => a -> Bool) 'c'"]
  , ["g x = show None", "h = show []", "k x = [] == []"], ["g x = count 0 where", "  count n = if x == x then show n else show x", "  other y = (x == y, show n2)", "  n2 = 1"], ["g : Show (Opt a) => a -> String", "g x = \"\""], ["g : Opt a => a", "g = g", "h : Eq b => a -> a", "h x = x", "k : Eq m => m Int -> Int", "k _ = 1", "l : Functor a => a -> a", "l x = x"]
  , ["g : Io Eq ()", "g = g", "h : Eq", "h = h", "k : Opt (Show Int)", "k = None"], ["g : Monad m => m a -> m (a, a)", "g m = do", "  x <- m", "  y <- m", "  pure (x, y)", "h = (g (Some 1), g (Pair 1 2), g [1])", "k m = g m == Some (1, 2)"], ["g x y = compare x.one y"], ["g f = map f (say 1) == same (say 1)", "h x = show (\\y -> x)"]
  , ["g : (Show a, Show a) => a -> String", "g x = show x", "h : (Eq a, Ord a) => a -> Bool", "h x = x == x"], ["g x = if show x == \"\" then x + 1 else 2", "h m = m >>= pure", "k m = map show (m <*> pure 1)"]
  , ["g f x = show (map f x)"], ["g x = show (pure x)"]
  -- do
  , ["g = do", "  say 1", "  _ <- do", "    x <- Some 1", "    Some x", "  say 2"]
  , ["g = do", "  say 1", "  query \"\"", "  say 2"], ["g = do", "  say 1", "  x <- query \"\"", "  let y = each say x", "  _ <- forAll same y", "  pure (y, x)"], ["g : Opt Int", "g = do", "  x <- Some 1", "  say x", "  y <- Some 'c'", "  pure y"]
  , ["g = do", "  let x = 1", "  let y = x", "  'c'"], ["g : Io {Con} ()", "g = do", "  say 1", "  _ <- query \"\"", "  say 2"], ["g = do", "  x <- 1", "  pure x", "h = do", "  Some x <- pure None", "  Some (x == 1)"], ["g m = do", "  m", "  pure 1", "h m f = do", "  x <- m", "  f x", "  pure (x == x)"]
  , ["g : a -> Io {Con} a", "g x = do", "  say 1", "  say 1", "  Some x", "h : Int", "h = do", "  say 1", "  say 1"], ["g : Monad m => (Int -> m a) -> m ()", "g f = do", "  _ <- f 1", "  say 1", "  pure ()"], ["g f = do", "  a <- f 1", "  b <- say a", "  h b", "h _ = query \"\""]
  , ["g = fromOpt (do", "  say 1", "  say 2) (Some (say 3))"], ["g x = do", "  _ <- x.one", "  y <- x.two", "  pure (y.one, (\\(Pair _ _) -> 1) x)"], ["type P = Io {Con, Db}", "g : P ()", "g = do", "  say 1", "  xs <- query \"\"", "  forAll2 say xs", "  forAll2 query [1]"]
  -- Right ones, for what becomes of them
  , ["g = ((\\x -> x == x) : Eq a => a -> Bool) 'c'", "h y = ((\\x -> (x < y, show x)) : Int -> (Bool, String)) 1"]
  , ["g : (Bool, String)", "g = (((\\x -> x == x) : Eq a => a -> Bool) 'c', ((\\x y -> show x <> show y) : (Show a, Show b) => a -> b -> String) [1] 'c')"]
  , ["class C a where", "  c : Eq b => b -> a -> String", "instance C Int where", "  c b n = if b == b then show n else \"\"", "instance (C a, Show a) => C [a] where", "  c b (x :: _) = c b x <> show x"
      , "g = c 'c' [1]", "h x = c [x] [[1]]", "k : (C a, Show a, Eq b) => a -> b -> String", "k x y = c y [x]"]
  , ["class C a where", "  c, d : a -> String", "one1 x = \"1\"", "instance C Int where", "  c = one1", "  d = show", "instance C a => C [a] where", "  c = one1", "  d = one1", "g = c 1 <> d 1 <> c [1] <> d [1]"]
  -- Several methods that don't cover everything, whose functions aren't in the order of the source
  , ["data Q = Q1 | Q2", "instance Show Q where", "  show Q1 = \"\"", "instance Eq Q where", "  Q1 == _ = True", "instance Ord Q where", "  compare Q1 Q2 = EQ", "g = do", "  Some x <- Some None", "  [y] <- Some [x]", "  Some y"]
  -- Names of the prelude that aren't there as they should be
  , ["g = (>>=)", "h = g (Some 1) Some"], ["g x = x <> x", "h = g 1", "k = g \"\"", "l = g [1]"] ]

-- | Whether every match has to cover everything, and nothing may refer to itself: then what is made of this can be run.
isTotal :: Known -> Bool
isTotal = any ((== "!") . fst)

-- | No expression can use this.
total :: (Text, Ty)
total = ("!", Var "!")

-- | What a definition of this name can use.
within :: Text -> Known -> Known
within x known = if isTotal known then filter ((/= x) . fst) known else known

-- | The equations of a function of a type, each line with something in front of it.
genDefinition :: Int -> Text -> Known -> Text -> Ty -> Gen [Text]
genDefinition n indent known f t = do
  k <- choose (0, arity t)
  let (args, result) = splitAt' k t
  equations <- frequency [(3, pure (1 :: Int)), (if k > 0 then 1 else 0, pure 2)]
  concat <$> for [1 .. equations] (\i -> do
    (ps, vars) <- patterns (isTotal known && i == equations) args
    (extra, own) <- frequency
      [ (4, pure ([], []))
      , (if n > 1 then 1 else 0, do
          u  <- genTy [] 1
          ls <- genDefinition (n - 2) (indent <> "    ") (within "w" (vars <> known)) "w" u
          pure (((indent <> "  where") : ls), [("w", u)])) ]
    let inner = own <> vars <> known
        start = indent <> T.unwords (f : ps)
    body <- frequency
      [ (4, (\e -> [start <> " = " <> e]) <$> expr n inner result)
      , (1, (\c e d -> [start, indent <> "  | " <> c <> " = " <> e, indent <> "  | otherwise = " <> d]) <$> expr 1 inner bool <*> expr n inner result <*> expr n inner result) ]
    pure (body <> extra))

arity :: Ty -> Int
arity = \case
  _ :-> t -> 1 + arity t
  _       -> 0

splitAt' :: Int -> Ty -> ([Ty], Ty)
splitAt' k = \case
  a :-> b | k > 0 -> first (a :) (splitAt' (k - 1) b)
  t               -> ([], t)

-- | Patterns for values of some types, and the variables that they bind, which are all different.
-- Perhaps only those that every value matches.
patterns :: Bool -> [Ty] -> Gen ([Text], Known)
patterns every ts = do
  names <- shuffle [ T.singleton c <> d | c <- ['m' .. 'z'], d <- ["", "1"] ]
  evalStateT ((\rs -> (map fst rs, concatMap snd rs)) <$> traverse (pat (2 :: Int)) ts) names
  where
    variable t = state (\ns -> (headDef "x" ns, drop 1 ns)) <&> \v -> (v, [(v, t)])
    pat n t = do
      k <- lift (choose (0, 9 :: Int))
      if n <= 0 || k < 4 then variable t else if k == 4 then pure ("_", []) else if k == 5
        then (\(v, b) (p, bs) -> ("(" <> v <> "@(" <> p <> "))", b <> bs)) <$> variable t <*> pat (n - 1) t
        else case t of
          Con c _ | every, c `notElem` ["(,)", "Pair", "Point"] -> variable t
          Con "[]" [u]     -> lift (elements [True, False]) >>= bool' (pure ("[]", [])) (join' "(" " :: " ")" <$> sequence [pat (n - 1) u, variable t])
          Con "(,)" us     -> join' "(" ", " ")" <$> traverse (pat (n - 1)) us
          Con "Opt" [u]    -> join' "(Some " " " ")" <$> sequence [pat (n - 1) u]
          Con "Tree" [u]   -> join' "(Node " " " ")" <$> sequence [variable t, pat (n - 1) u, pat (n - 1) t]
          Con "Pair" [u, v] -> lift (elements [True, False]) >>= bool' (join' "(Pair " " " ")" <$> sequence [pat (n - 1) u, pat (n - 1) v])
            (join' "(Pair { two = " "" " })" <$> sequence [pat (n - 1) v])
          Con "Point" []   -> pure ("(Point { one, name })", [("one", int), ("name", string)]) <* pass
          Con "Int" []     -> pure ("1", [])
          Con "String" []  -> pure ("\"s\"", [])
          Con "Bool" []    -> pure ("True", [])
          _                -> variable t
    bool' yes no b = if b then yes else no
    join' open between close ps = (open <> T.intercalate between (map fst ps) <> close, concatMap snd ps)

-- * Expressions

-- | An expression of a type, in parentheses if it could need them.
expr :: Int -> Known -> Ty -> Gen Text
expr n known t
  | n <= 0    = simple
  | otherwise = frequency $
      [ (2, simple), (8, application), (1, letIn), (1, conditional), (2, caseOf)
      , (1, (\e -> "(" <> e <> " : " <> written t <> ")") <$> sub t `unlessOpen` simple), (1, projection)
      , (1, (\f x -> "(" <> f <> " $ " <> x <> ")") <$> sub (int :-> t) <*> sub int) ]
      <> case t of
        _ :-> _          -> [(14, lambda)]
        Con "Int" []     -> [ (3, do
          -- Without parentheses, fixities matter.
          let operator = elements ["+", "-", "*"]
          (a, o, b, p, c) <- (,,,,) <$> sub int <*> operator <*> sub int <*> operator <*> sub int
          minus <- elements ["", "-"]
          pure ("(" <> T.unwords [minus <> a, o, b, p, c] <> ")")) | isTotal known ] <> [ (3, (\a o b -> "(" <> a <> " " <> o <> " " <> b <> ")") <$> sub int <*> elements ["+", "-", "*", "`div`"] <*> sub int), (1, (\a -> "(-" <> a <> ")") <$> sub int) ]
        Con "Bool" []    -> [(3, (if isTotal known then genData 1 else genTy [] 1) >>= \u -> (\a o b -> "(" <> a <> " " <> o <> " " <> b <> ")") <$> (decided u <$> sub u) <*> elements (["==", "<"] <> (if isTotal known then ["/=", "<=", ">", ">="] else [])) <*> sub u), (1, (\a b -> "(" <> a <> " && " <> b <> ")") <$> sub bool <*> sub bool)]
        Con "[]" [u]     -> [ (3, (\es -> "[" <> T.intercalate ", " es <> "]") <$> (choose (1, 3) >>= \k -> vectorOf k (sub u))), (2, (\a b -> "(" <> a <> " :: " <> b <> ")") <$> sub u <*> sub t) ]
        Con "(,)" us     -> [(8, (\es -> "(" <> T.intercalate ", " es <> ")") <$> traverse sub us)]
        Con "Pair" [u, v] -> [ (3, (\a b -> "(Pair { two = " <> b <> ", one = " <> a <> " })") <$> sub u <*> sub v), (2, (\p b -> "(" <> p <> " { two = " <> b <> " })") <$> sub t <*> sub v) ]
        Con "Point" []   -> [(2, (\p a -> "(" <> p <> " { one = " <> a <> " })") <$> sub t <*> sub int)]
        Io r u           -> [(6, do
          v  <- genTy [] 1
          -- Each of the two can have fewer effects.
          a  <- expr (n - 1) known (Io r v)
          (ps, vars) <- patterns (isTotal known) [v]
          b  <- expr (n - 1) (vars <> known) (Io r u)
          -- Without classes there is no do.
          pure (if any ((== "pure") . fst) known then "(do \1" <> T.concat ps <> " <- " <> a <> "\2" <> b <> "\3)"
            else "(chain " <> a <> " (\\" <> T.concat ps <> " -> " <> b <> "))"))]
        _                -> []
  where
    sub u = expr (n - 1) known u
    -- Nothing else may say which instance is needed, as in @show None@.
    decided u e = if isTotal known then "(" <> e <> " : " <> written u <> ")" else e
    needsClass = \case
      Any v -> not (null (classesOf v))
      _     -> False
    simple = case [ x | (x, u) <- known, isJust (matching u t) , x /= "anything" ] of
      []      -> literal
      xs@(_ : _) -> frequency [(2, elements (take 6 xs)), (3, literal)]
    literal = case t of
      -- What programs compute only says something if values differ.
      Con "Int" [] | isTotal known    -> elements ["1", "2", "3", "0x1f"]
      Con "Char" [] | isTotal known   -> elements ["'b'", "'c'"]
      Con "String" [] | isTotal known -> elements ["\"\"", "\"s\"", "\"t\""]
      Con "Bool" [] | isTotal known   -> elements ["True", "False", "otherwise"]
      Con "Point" [] | isTotal known  -> elements ["(Point 1 \"p\")", "(Point 1 \"q\")", "(Point 2 \"p\")"]
      Con "Int" []    -> elements ["1", "0x1f"]
      Con "Char" []   -> pure "'c'"
      Con "String" [] -> pure "\"s\""
      Con "Bool" []   -> elements ["True", "otherwise"]
      Con "[]" _      -> pure "[]"
      Con "Opt" _     -> pure "None"
      Con "Tree" _    -> pure "Leaf"
      Con "()" []     -> pure "()"
      Con "Point" []  -> pure "(Point 1 \"p\")"
      a :-> _ | a == t -> pure "same"
      _ :-> u | deep -> (\e -> "(\\_ -> " <> e <> ")") <$> expr (n - 1) known u
      Con "(,)" us | deep -> (\es -> "(" <> T.intercalate ", " es <> ")") <$> traverse (expr (n - 1) known) us
      Io _ u | deep  -> (\e -> "(Ret " <> e <> ")") <$> expr (n - 1) known u
      Con "Pair" us | isTotal known -> (\es -> "(Pair " <> T.unwords es <> ")") <$> traverse (expr (n - 1) known) us
      Con "Wrap" _ | isTotal known -> pure "(Wrap None 1)"
      _               -> pure "anything"
    -- Types come to an end, too, but the others would become too long.
    deep = isTotal known || n > negate 3
    unlessOpen yes no = if closed t then yes else no
    closed = \case
      Var _    -> False
      a :-> b  -> closed a && closed b
      Con _ ts -> all closed ts
      Io _ u   -> closed u
      Any _    -> False
    -- Something that gives this when it is applied to enough.
    application = case [ (x, args, m) | (x, u) <- known, x /= "anything", k <- [1 .. arity u], let (args, r) = splitAt' k u, Just m <- [matching r t] ] of
      [] -> simple
      xs -> do
        (x, args, m) <- elements xs
        -- Variables that the result says nothing about can be anything.
        others <- Map.fromList <$> for ["a", "b", "c"] (\v -> (,) v . Right <$> genTy [] 1)
        es <- for args $ \a -> let u = replaced (Map.union m others) a in (if needsClass a then decided u else identity) <$> sub u
        pure ("(" <> T.unwords (x : es) <> ")")
    lambda = case t of
      _ | arity t > 0 -> do
        k <- choose (1, arity t)
        let (args, r) = splitAt' k t
        (ps, vars) <- patterns (isTotal known) args
        e <- expr (n - 1) (vars <> known) r
        frequency
          [ (2, pure ("(\\" <> T.unwords ps <> " -> " <> e <> ")"))
          , (1, lambdaCase) ]
      _ -> simple
    lambdaCase = case t of
      u :-> r -> (\as -> "(\\case \1" <> as <> "\3)") <$> alternatives u r
      _       -> simple
    letIn = do
      u  <- genTy [] 1
      x  <- elements ["v", "l"]
      (ps, vars, w) <- frequency [(1, pure ([], [], u)), (1, genTy [] 1 >>= \a -> (\(ps, vars) -> (ps, vars, a :-> u)) <$> patterns (isTotal known) [a])]
      d  <- expr (n - 1) (within x (vars <> known)) u
      e  <- expr (n - 1) ((x, w) : filter ((/= x) . fst) known) t
      pure ("(let " <> T.unwords (x : ps) <> " = " <> d <> " in " <> e <> ")")
    conditional = (\c a b -> "(if " <> c <> " then " <> a <> " else " <> b <> ")") <$> sub bool <*> sub t <*> sub t
    caseOf = do
      u  <- genTy [] 2
      as <- alternatives u t
      (\x -> "(case " <> x <> " of \1" <> as <> "\3)") <$> sub u
    alternatives u r = do
      k <- choose (1, 2 :: Int)
      T.intercalate "\2" <$> for [1 .. k] (\i -> patterns (isTotal known && i == k) [u] >>= \(ps, vars) -> (\a -> T.concat ps <> " -> " <> a) <$> expr (n - 1) (vars <> known) r)
    projection = elements [True, False] >>= \isFirst -> do
      u <- genTy [] 1
      let pair  = Con "Pair" (if isFirst then [t, u] else [u, t])
          -- Which record it is has to be known.
          noted = if closed t then " : " <> written pair else ""
      if closed t || not isFirst
        then (\p -> "(" <> p <> noted <> ")" <> (if isFirst then ".one" else ".two")) <$> sub pair
        else simple

-- | Lays out blocks: \1 is where the first of its items begins, \2 is between two of them, and \3 is its end.
blocks :: Text -> Text
blocks = T.concat . go (0 :: Int) []
  where
    go column open t = case T.span (`notElem` ("\1\2\3\n" :: [Char])) t of
      (plain, rest) -> plain : (let here = column + T.length plain in case (T.uncons rest, open) of
        (Nothing, _)                -> []
        (Just ('\1', more), _)      -> go here (here : open) more
        (Just ('\2', more), c : _)  -> "\n" : T.replicate c " " : go c open more
        (Just ('\3', more), _)      -> go here (drop 1 open) more
        (Just (_, more), _)         -> "\n" : go 0 open more)

-- * Older versions

-- | A program with an older version of it behind it, in which some of its constructors weren't there yet, and perhaps not
-- all of its definitions.
withOlder :: Text -> Gen Text
withOlder src = do
  ls   <- catMaybes <$> traverse older (T.lines src)
  gone <- frequency [(1, pure ""), (2, elements ("" : [ n | l <- T.lines src, n : _ <- [T.words l], T.take 1 l /= " ", T.all C.isAlphaNum n, n `notElem` ["data", "type", "class", "instance", "module", "import"] ]))]
  pure (src <> "\1" <> T.unlines [ if take 1 (T.words l) == [gone] then "was_" <> l else l | l <- ls ])
  where
    older l
      | "data " `T.isPrefixOf` l, not (T.any (== '{') l), c : cs' <- T.splitOn " | " l = do
          kept <- traverse (\x -> (\k -> [ x | k > 0 ]) <$> choose (0, 2 :: Int)) cs'
          pure (Just (T.intercalate " | " (c : concat kept)))
      | Just rest <- T.stripPrefix "| " (T.stripStart l), T.any C.isAsciiUpper (T.take 1 rest) =
          (\k -> if k > 0 then Just l else Nothing) <$> choose (0, 2 :: Int)
      | otherwise = pure (Just l)

-- | Programs that use much of what comes with the compiler, which the compiler in the language itself has checked before: right and wrong ones.
acrossModules :: ([Text], [Text])
acrossModules = (map T.unlines
  [ [ "class Monad m => Logs m where", "  note : String -> m ()", "  notes : [String] -> m ()", "  notes xs = foldr (\\x rest -> note x >>= \\_ -> rest) (pure ()) xs", "data W a = W [String] a deriving (Eq, Ord, Show)", "instance Functor W where", "  map f (W l a) = W l (f a)", "instance Pointed W where", "  pure a = W [] a", "instance Applicative W where", "  W l f <*> W k a = W (l ++ k) (f a)", "instance Monad W where", "  W l a >>= f = case f a of", "    W k b -> W (l ++ k) b", "instance Logs W where", "  note s = W [s] ()", "twice m = do", "  note \"a\"", "  x <- m", "  notes [\"b\", \"c\"]", "  pure (x, x)", "main = show (twice (W [] 1))" ]
  , [ "import Map (Map)", "import Set (Set)", "import Bytes (Bytes)", "data T k = T (Map k (Maybe [k])) (Result k Bool) | U (k, Ordering) deriving (Eq, Show)", "data V a = V Bytes (Maybe a) | N (V [a]) deriving (Eq, Ord)", "data P f = P (f Int)", "f t u = (t == u, show t, V Bytes.empty (Just 1) < N (V Bytes.empty Nothing))", "g : Ord a => a -> Set a -> Map a Int", "g x s = Map.insert x 1 (Set.toMap (\\_ -> 2) s)", "main = f (U (1, LT)) (T (g' 1) (Ok True))", "g' x = Map.singleton x (Just [x])" ]
  , [ "import Map (Map)", "import Set (Set)", "class Sized a where", "  sizeOf : a -> Int", "  sizeOf _ = 1", "  isSmall : a -> Bool", "  isSmall x = sizeOf x < 10", "instance Sized (Map k v) where", "  sizeOf m = Map.size m", "instance Sized (Set a) where", "  sizeOf s = Set.size s", "instance Sized Int where", "instance Sized a => Sized (Maybe a) where", "  sizeOf m = fromMaybe 0 (map sizeOf m)", "instance (Sized a, Sized b) => Sized (a, b) where", "  sizeOf (a, b) = sizeOf a + sizeOf b", "main = (sizeOf (Just 1, Map.fromList [(1, Set.empty)]), isSmall (Set.fromList (unpack \"\")), isSmall 'c')", "instance Sized Char where" ]
  , [ "class Functor f => Shape f where", "  shape : f a -> f ()", "  shape x = map (\\_ -> ()) x", "instance Shape Maybe where", "instance Shape [] where", "  shape xs = replicate (length xs) ()", "class (Ord a, Show a) => Key a where", "  key : a -> String", "  key x = if x == x && x <= x then show x else \"\"", "instance Key Int where", "instance Key a => Key [a] where", "  key xs = concatStrings (map key xs)", "same : Key a => a -> a -> Bool", "same x y = key x == key y && compare x y == EQ", "main = (shape (Just 1), shape [1], same [1] [2])" ]
  , [ "type Go r = Eff {Console | r}", "type Logged = Eff {Console, Llm}", "data Job {r} a = Job (Eff r a) | Both (Job r a) (Job r a)", "run : Job r a -> Eff r a", "run (Job e) = e", "run (Both a b) = run a >>= \\_ -> run b", "say : Handle Console -> String -> Go r ()", "say h s = consolePrint h s", "both : Handle Console -> Logged Int -> Logged Int", "both h e = do", "  say h \"a\"", "  x <- run (Job e)", "  say h (show x)", "  pure (x + 1)", "main : Resolver -> Eff r ()", "main res = resolve res console \"Terminal\" >>= \\case", "  Ok h -> pure ()", "  Err _ -> pure ()" ]
  , [ "import Prelude hiding (Maybe(..), Eq(..), (<>), map)", "class Eq a where", "  (==) : a -> a -> Bool", "data Maybe a = Just a | Nothing deriving (Show)", "instance Eq Int where", "  a == b = a Prelude.== b", "instance Eq (Prelude.Maybe a) where", "  _ == _ = True", "a <> b = Just (a == b)", "map f x = f x", "main = (1 <> 2, Prelude.Just 1 <> Prelude.Nothing, Prelude.map show [1], 1 < 2)" ]
  , [ "import List", "import Handlers (Clause, on, handling)", "data Card = Card { rank : Int, suit : Suit } deriving (Eq, Ord, Show)", "data Suit = Clubs | Hearts deriving (Eq, Ord, Show)", "instance Semigroup Card where", "  a <> b = if a < b then b else a { suit = b.suit }", "best cs = List.sortOn (\\c -> (c.suit, 0 - c.rank)) cs", "quiet : [Clause r]", "quiet = []", "main = show (best [Card 1 Hearts, Card { rank = 2, suit = Clubs } <> Card 3 Clubs])" ]
  , [ "module Demo () where", "import Other", "import Map", "f x = Other.g x (Map.singleton x Other.zero)", "main = f 1 == f 2", "module Other (g, zero, Tree(..)) where", "import Map (Map)", "data Tree a = Leaf | Node (Tree a) a (Tree a) deriving (Eq, Ord, Show)", "instance Functor Tree where", "  map _ Leaf = Leaf", "  map f (Node l x r) = Node (map f l) (f x) (map f r)", "zero = Node Leaf 0 Leaf", "g : Ord k => k -> Map k (Tree Int) -> Maybe (Tree String)", "g k m = map (map show) (Map.lookup k m)" ] ], map T.unlines
  [ [ "data F = F (Int -> Int) deriving (Eq)", "f = F (\\x -> x) == F (\\x -> x)", "g = show (\\x -> x)", "h = Just (\\x -> x) == Nothing" ]
  , [ "import Map (Map)", "class Monad m => M m where", "  m : m Int", "instance M Maybe where", "  m = Just 'c'", "instance M (Map k) where", "  m = Map.empty", "instance M [] where", "f = Map.fromList [(F, 1)]", "data F = F" ]
  , [ "class Functor f => C f where", "  c : f -> Int", "class Eq a => D a where", "  d : a Int -> Int", "data T {r} = T (Eff {Console | r} ())", "f : T Int -> Maybe", "f x = x", "g : Eff Int ()", "g = pure ()" ]
  , [ "f m = case m of", "  Just LT -> 1", "  Nothing -> 2", "g (Ok (x :: _)) = x", "g (Err _) = 1" ]
  , [ "import List", "f = List.sort 'c'", "g = undecided", "  where undecided = show (pure 1)", "h : a -> String", "h x = show [x]", "k = 1 + \"a\"", "l = k <> show (Err 1)" ]
  , [ "import List", "f m = case m of", "  Just x -> List.sort x", "g o = case o of", "  LT -> 1", "  GT -> 2" ]
  , [ "import Set", "f s = case Set.toList s of", "  [x] | x > 1 -> x", "  [] -> 0", "main = f (Set.fromList [1])" ]
  , [ "class Ord a => Rank a where", "  rank : a -> Int", "data T = T deriving (Eq)", "instance Rank T where", "  rank _ = 1", "instance Rank (Eff r a) where", "  rank _ = 2" ] ])

-- | Programs with their older versions: those with catch-alls to report, and others.
newConstructors :: ([(Text, Text)], [(Text, Text)])
newConstructors =
  ( [ (before <> f, after <> f)
    | f <- canLogin : map T.unlines
        [ ["f : S -> Int -> Int", "f Active 1 = 1", "f other _ = 2"], ["f a b = case (a, b) of", "  (Active, Active) -> 1", "  (Gone, _) -> 2", "  _ -> 3"]
        , ["f m = case m of", "  None -> 0", "  Some Active -> 1", "  Some _ -> 2"], ["f xs = case xs of", "  Active :: _ -> 1", "  _ -> 2"], ["f = \\case", "  Active -> 1", "  _ -> 2"], ["f xs = case xs of", "  [_, Active] -> 1", "  [Gone] -> 3", "  _ -> 2"]
        , ["f p = case p of", "  (1, Active) -> 1", "  (1, _) -> 2", "  _ -> 3"], ["f p = case p of", "  (1, Active) -> 1", "  (2, Gone) -> 1", "  (_, Gone) -> 2", "  _ -> 3"]
        , ["f x = g x", "  where", "    g Active = 1", "    g _ = 2"], ["f m = [\\s -> case s of", "    Active | True -> 1", "    x@y -> 2]"], ["class C a where", "  c : a -> S -> Int", "  c _ Gone = 1", "  c _ _ = 2"]
        , ["class C a where", "  c : a -> Int", "instance C S where", "  c Active = 1", "  c _ = 2", "instance C Int where", "  c _ = 2", "instance C [a] where", "  c _ = case Active of", "    Gone -> 1", "    _ -> 2"]
        , ["f a b = case (a, b) of", "  (Active, On) -> 1", "  _ -> 2"], ["f a b = case (a, b) of", "  (_, On) -> 1", "  (Trial _, _) -> 1", "  (_, _) -> 2"], ["f s = if True then case s of", "    Active -> 1", "    _ -> 2", "  else 0", "g s = case s of", "  Trial 1 -> 1", "  _ -> 2"]
        , ["f p = case p of", "  (Active, Off) -> 1", "  (Trial _, Off) -> 1", "  (Gone, Off) -> 1", "  (Paused, Off) -> 1", "  (_, On) -> 2", "  _ -> 3"], ["f p = case p of", "  (1, Active) -> 1", "  _ -> 3"]
        , ["f r s = (case s of", "  Active -> r", "  _ -> r).one"], ["f s = (case s of", "  Active -> R 1", "  _ -> R 2) { one = 2 }"], ["f s = -(case s of", "  Active -> 1", "  _ -> 2)"] ] ]
    <> [ (classBasis <> parts "data S = Active | Gone\n", classBasis <> parts "data S = Active | Trial Int | Gone | Paused\n") ]
  , [ (after <> canLogin, after <> canLogin), (before, after <> canLogin)
    , (before <> inst "Int", after <> inst "Int" <> instS), (before <> inst "(Opt a)", after <> inst "(Opt a)" <> instS)
    , (before <> T.unlines ["f p = case p of", "  (1, Active) -> 1", "  (2, _) -> 2"], after <> T.unlines ["f p = case p of", "  (1, Active) -> 1", "  (2, _) -> 2"])
    , ("data L a = L a", "data L a = L a | M\n" <> inst "Int" <> "instance C (L a) where\n  c (L _) = 1\n  c _ = 2\n"), ("data L a = L a\ndata K a = K a\n" <> inst "(K a)", "data L a = L a | M\ndata K a = K a | N\n" <> inst "(K a)" <> "instance C (L a) where\n  c (L _) = 1\n  c _ = 2\n") ] )
  where
    inst t   = "class C a where\n  c : a -> Int\ninstance C " <> t <> " where\n  c _ = 1\n"
    instS    = "instance C S where\n  c Active = 1\n  c _ = 2\n"
    before   = "data S = Active | Gone\ndata W = On\ndata Opt a = None | Some a\ndata R = R { one : Int }\n"
    after    = "data S = Active | Trial Int | Gone | Paused\ndata W = On | Off | Dim\ndata Opt a = None | Some a\ndata R = R { one : Int }\ndata New = A | B\nnew A = 1\nnew _ = 2\nnew2 Active = 1\nnew2 _ = 2\n"
    parts d  = d <> T.unlines
      ["f = do", "  x <- case Active of", "    Active -> Some 1", "    _ -> None", "  let y = case Active of", "        Active -> 1", "        _ -> 2", "  case Gone of", "    Gone -> Some x", "    _ -> Some y"]
    canLogin = "canLogin s = case s of\n  Active -> True\n  _ -> False\n"

-- * Mistakes

-- | A program in which something is exchanged for something else of the program: a name for one that also begins with a
-- small or a capital letter, or a literal for another one. The program stays what it is up to some line.
spoiled :: Int -> Text -> Gen Text
spoiled start src = do
  let (before, after) = splitAt start (T.lines src)
      tokens          = T.groupBy (\a b -> isWord a && isWord b) (T.unlines after)
      kinds           = zip [0 :: Int ..] tokens
      words'          = [ (i, w) | (i, w) <- kinds, Just (c, _) <- [T.uncons w], C.isAlphaNum c, w `notElem` keywords ]
  case words' of
    [] -> pure src
    _  -> do
      (i, w) <- elements words'
      let kind x = T.map (\c -> if C.isDigit c then '0' else if C.isUpper c then 'A' else 'a') (T.take 1 x)
      other <- frequency
        [ (6, elements [ v | (_, v) <- words', kind v == kind w ])
        , (1, elements ["1", "\"s\"", "'c'", "()", "[]"]) ]
      pure (T.unlines before <> T.concat [ if j == i then other else x | (j, x) <- kinds ])
  where
    isWord c = C.isAlphaNum c || c == '_' || c == '\''
    keywords = [ "let", "in", "case", "of", "if", "then", "else", "where", "data", "type", "class", "instance", "module", "import", "do", "deriving", "hiding", "as", "infixl", "infixr", "infix" ]

-- | A source with a token that is missing, doubled, or swapped with another, or with a line that is indented differently.
misplaced :: Text -> Gen Text
misplaced src = do
  let tokens = T.groupBy (\a b -> kind a == kind b && kind a /= 3) src
      count  = length tokens
      solid  = [ i | (i, t) <- zip [0 :: Int ..] tokens, not (T.all C.isSpace t) ]
      ls     = T.lines src
  i <- elements (if null solid then [0] else solid)
  j <- elements (if null solid then [0] else solid)
  l <- choose (0, length ls - 1)
  let changed f = T.concat [ f k t | (k, t) <- zip [0 ..] tokens ]
      line f    = T.unlines [ if k == l then f x else x | (k, x) <- zip [0 ..] ls ]
      at k      = fromMaybe "" (tokens `atMay` k)
  if count == 0 then pure src else elements
    [ changed (\k t -> if k == i then "" else t)
    , changed (\k t -> if k == i then t <> " " <> t else t)
    , changed (\k t -> if k == i then at j else if k == j then at i else t)
    , line (" " <>), line (T.drop 1) ]
  where
    -- Brackets and the like are tokens of their own.
    kind :: Char -> Int
    kind c
      | C.isAlphaNum c || c == '_' || c == '\'' = 0
      | c == '\n'                              = 1
      | C.isSpace c                            = 2
      | c `elem` ("()[]{},\"`" :: [Char])       = 3
      | otherwise                              = 4
