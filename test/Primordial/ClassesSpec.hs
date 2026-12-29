{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Type classes, from the source to what programs with them give.
module Primordial.ClassesSpec
  ( spec_classes
  ) where

import Primordial.Prelude

import Test.Hspec ( Expectation
                  , Spec
                  , describe
                  , it
                  , shouldBe
                  , shouldSatisfy
                  )

import qualified Data.Map.Strict as Map
import qualified Data.Text       as T

import Primordial.Compile ( checkProgram
                          , checkedDefinitions
                          )
import Primordial.Run     ( runMain )
import Primordial.Typecheck.Types ( renderScheme )

infix 1 `gives`, `rejected`

-- | What a program with a @main : String@ gives.
gives :: [Text] -> Text -> Expectation
gives src expected = runMain (T.unlines src) >>= (`shouldBe` Right (show expected))

rejected :: [Text] -> Text -> Expectation
rejected src why = either identity (const "accepted") (void (checkProgram "t" (T.unlines src))) `shouldSatisfy` T.isInfixOf why

spec_classes :: Spec
spec_classes = do
  describe "a class" $ do
    it "has methods with defaults, for each of its instances" $
      [ "class Pretty a where", "  pretty, loudly : a -> String", "  loudly x = pretty x <> \"!\""
        , "data A = A", "data B = B"
        , "instance Pretty A where", "  pretty _ = \"a\""
        , "instance Pretty B where", "  pretty _ = \"b\"", "  loudly _ = \"B\""
        , "main = pretty A <> loudly A <> pretty B <> loudly B" ] `gives` "aa!bB"
    it "can have superclasses, which come with the constraint" $
      [ "class Eq a => Next a where", "  next : a -> a"
        , "class (Next a, Show a) => Counter a where", "  start : a"
        , "instance Next Int where", "  next n = n + 1"
        , "instance Counter Int where", "  start = 5"
        , "f : Counter a => a -> String", "f x = show (next x) <> show (x == start, x /= start)"
        , "main = f 5" ] `gives` "6(True, False)"
    it "can have operators and methods with constraints of their own" $
      [ "infixr 5 +++"
        , "class Plus a where", "  (+++) : a -> a -> a", "  labelled : Show b => b -> a -> (String, a)", "  labelled b x = (show b, x)"
        , "instance Plus Int where", "  a +++ b = a * 10 + b"
        , "main = show (labelled 'c' (1 +++ 2 +++ 3), labelled [True] (4 : Int))" ] `gives` "((\"'c'\", 33), (\"[True]\", 4))"
    it "can be used by other modules, which can add instances for their own types" $ do
      let shapes = [ "module Shapes (Area(..), Sq(..), total) where"
                   , "class Area a where", "  area : a -> Int", "  twice : a -> Int", "  twice x = 2 * area x"
                   , "data Sq = Sq Int", "instance Area Sq where", "  area (Sq n) = n * n"
                   , "total : Area a => [a] -> Int", "total xs = foldl (\\n x -> n + area x) 0 xs" ]
      ([ "import Shapes", "data R = R Int Int", "instance Shapes.Area R where", "  area (R a b) = a * b"
       , "main = show (Shapes.total [R 1 2, R 3 4], Shapes.twice (R 1 5), Shapes.total [Shapes.Sq 3])" ] <> shapes) `gives` "(14, 10, 9)"
      ([ "import Shapes (Area(..), Sq(..))", "area2 : Area a => a -> Int", "area2 x = area x", "main = show (area2 (Sq 2))" ] <> shapes) `gives` "4"
      ([ "import Shapes", "instance Shapes.Area Int where", "  area n = n", "main = show (Shapes.twice (4 : Int))" ] <> shapes)
        `rejected` "an instance has to be in the module that defines the class or the type"
    it "can have the name of one in another module" $
      [ "import A", "class C a where", "  c : a -> Int", "data T = T", "instance C T where", "  c _ = 1", "instance A.C T where", "  c _ = 2"
        , "main = show (c T, A.c T, A.c A.T)"
        , "module A (C(..), T(..)) where", "class C a where", "  c : a -> Int", "data T = T", "instance C T where", "  c _ = 3" ] `gives` "(1, 2, 3)"
    it "can replace one of the prelude" $
      [ "import Prelude hiding (Show(..))", "class Show a where", "  show : a -> String"
        , "instance Show Int where", "  show _ = \"mine\"", "main = show 1 <> Prelude.show 1" ] `gives` "mine1"

    it "is checked where it is declared" $ do
      [ "class C r where", "  c : Eff r ()" ] `rejected` "the variable of a class is a type or a type constructor, so 'r' can't be a row"
      [ "class B a => A a where", "  a : a", "class A a => B a where", "  b : a" ] `rejected` "the class 'A' is its own superclass"
      [ "class C a where", "  c : Int" ] `rejected` "the type of a method has to mention 'a'"

  describe "constraints" $ do
    it "are inferred, without those that follow from others" $ do
      [ "biggest x y = if x < y || x == y then show y else show x", "main = biggest 1 2 <> biggest 'b' 'a'" ] `gives` "2'b'"
      [ "f x y = x == y || x < y", "g : Eq a => a -> Bool", "g x = f x x", "main = \"\"" ] `rejected` "this needs an instance of 'Ord' for the type 'a'"
    it "are shared by definitions that refer to each other" $
      [ "same n x y = if n == 0 then x == y else other (n - 1) x y"
        , "other n x y = if n == 0 then x /= y else same (n - 1) x y"
        , "main = show (same 2 'a' 'a', same 3 \"a\" \"a\", other 0 [1] [2])" ] `gives` "(True, False, True)"
    it "work for local definitions, which can use those around them" $ do
      [ "count : Eq a => a -> [a] -> Int", "count x ys = length (filter same ys)", "  where", "    same y = y == x"
        , "main = show (count 'a' (unpack \"banana\"))" ] `gives` "3"
      [ "f x = let eq a b = a == b in (eq x x, eq 'a' 'b', let g f = f x in g show)", "main = show (f 1)" ] `gives` "(True, False, \"1\")"
    it "work for definitions that hide others of the same name" $
      [ "f x = if x == x then (\\f -> f 1) (\\n -> n + 1) else f x", "main = show (f 'a')" ] `gives` "2"
    it "work with recursion at other types" $
      [ "data Nest a = Flat a | Nest (Nest (a, a))", "f : Show a => Nest a -> String", "f (Flat x) = show x", "f (Nest n) = f n"
        , "main = f (Nest (Nest (Flat ((1, 2), (3, 4)))))" ] `gives` "((1, 2), (3, 4))"
    it "can be in annotations" $
      [ "main = ((\\x -> show x) : Show a => a -> String) 1" ] `gives` "1"
    it "are not given to values, which are computed only once" $ do
      [ "showAll = map show", "main = concatStrings (showAll [1, 2])" ] `gives` "12"
      [ "showAll = map show", "main = concatStrings (showAll [1, 2] ++ showAll \"a\")" ] `rejected` "type mismatch"
      [ "showAll = map show", "main = concatStrings (showAll [1, 2] ++ showAll ['a'])" ] `rejected` "type mismatch"
      [ "showAll : Show a => [a] -> [String]", "showAll = map show", "main = concatStrings (showAll [1, 2] ++ showAll ['a'])" ] `gives` "12'a'"
    it "need a type that is known" $
      [ "main = show []" ] `rejected` "it is not known for which type this needs an instance of 'Show'"
    it "are about a variable of the type" $ do
      [ "f : Eq b => a -> a", "f x = x" ] `rejected` "the constraint is about 'b', which the type doesn't mention"
      [ "f : Eq [a] => a -> a", "f x = x" ] `rejected` "a constraint has to be about a type variable"
      [ "f : Maybe a => a -> a", "f x = x" ] `rejected` "'Maybe' is not a class"
      [ "f : Eq -> Int", "f _ = 1" ] `rejected` "'Eq' is a class, not a type"

  describe "an instance" $ do
    it "can depend on others" $
      [ "class Size a where", "  size : a -> Int", "instance Size Int where", "  size n = n"
        , "instance Size a => Size [a] where", "  size xs = foldl (\\n x -> n + size x) 0 xs"
        , "instance (Size a, Size b) => Size (a, b) where", "  size (a, b) = size a * size b"
        , "main = show (size [([1, 2], 3), ([4], 5)])" ] `gives` "29"
    it "needs the instances of the superclasses" $
      [ "data T = T", "instance Ord T where", "  compare _ _ = EQ" ] `rejected` "the type 'T' has no instance of 'Eq'"
    it "has exactly the methods of the class" $ do
      [ "data T = T", "instance Show T" ] `rejected` "this instance needs a definition of 'show'"
      [ "data T = T", "instance Show T where", "  show _ = \"\"", "  shout _ = \"\"" ] `rejected` "the class 'Show' has no method 'shout'"
      [ "data T = T", "instance Show T where", "  show _ = 1" ] `rejected` "type mismatch"
    it "has to cover all cases" $
      [ "data T = A | B", "instance Eq T where", "  A == A = True", "  B == B = True" ] `rejected` "non-exhaustive patterns in '== of Eq T'"
    it "is for a type with variables, and the only one" $ do
      [ "class C a where", "  c : a -> Int", "instance C [Int] where", "  c _ = 1" ] `rejected` "a different variable for each parameter"
      [ "class C a where", "  c : a -> Int", "type I = Int", "instance C I where", "  c _ = 1" ] `rejected` "can't be for a type synonym"
      [ "data T = T deriving (Eq)", "instance Eq T where", "  _ == _ = True" ] `rejected` "there is already an instance of 'Eq' for the type 'T'"

  it "shows every Int, also the smallest one" $
    [ "main = show [0, 7, -1, -9, -10, -11, -100, -305, 9223372036854775807, -9223372036854775807, -9223372036854775808]" ] `gives`
      "[0, 7, -1, -9, -10, -11, -100, -305, 9223372036854775807, -9223372036854775807, -9223372036854775808]"

  describe "a class of type constructors" $ do
    it "has instances for those that lack an argument" $ do
      [ "main = show (map (\\n -> n + 1) [1, 2], map not (Just True), map showInt (Ok 1 : Result Char Int))" ] `gives` "([2, 3], Just False, Ok \"1\")"
      [ "f : Applicative f => f Int -> f Int -> f Int", "f a b = map (\\x y -> x * 10 + y) a <*> b"
        , "main = show (f [1, 2] [3, 4], f (Just 1) (Just 2), f (Just 1) Nothing, f (Err 'a') (Err 'b'))" ] `gives` "([13, 14, 23, 24], Just 12, Nothing, Err 'a')"
      [ "main = show ([1, 2] >>= \\x -> [x, x * 10] >>= \\y -> pure (y + 1), Just 1 >>= \\_ -> (Nothing : Maybe Int))" ] `gives` "([2, 11, 3, 21], Nothing)"
    it "can be declared, with types of its own, and superclasses" $
      [ "data Tree a = Leaf | Node (Tree a) a (Tree a)"
        , "class Functor t => Container t where", "  toList : t a -> [a]", "  size : t a -> Int", "  size t = length (toList t)"
        , "instance Functor Tree where", "  map _ Leaf = Leaf", "  map f (Node l x r) = Node (map f l) (f x) (map f r)"
        , "instance Container Tree where", "  toList Leaf = []", "  toList (Node l x r) = toList l ++ x :: toList r"
        , "instance Container [] where", "  toList xs = xs"
        , "shown : (Container t, Show a) => t a -> (Int, [String])", "shown t = (size t, toList (map show t))"
        , "main = show (shown (Node Leaf 1 (Node Leaf 2 Leaf)), shown ['a'])" ] `gives` "((2, [\"1\", \"2\"]), (1, [\"'a'\"]))"
    it "can be asked for by a type that has a parameter for the constructor" $
      [ "data Both f a = Both (f a) (f a)"
        , "instance Functor f => Functor (Both f) where", "  map g (Both x y) = Both (map g x) (map g y)"
        , "main = case map show (Both [1] [2, 3]) of", "  Both x y -> show (x, y)" ] `gives` "([\"1\"], [\"2\", \"3\"])"
    it "is not for types, or for constructors that lack another number" $ do
      [ "class C f where", "  c : f a -> Int", "instance C Int where", "  c _ = 1" ] `rejected` "this has to be a type constructor that lacks 1 argument"
      [ "data P a b = P a b", "instance Functor P where", "  map _ x = x" ] `rejected` "lacks 1 argument, as in P a"
      [ "f : Functor m => m -> Int", "f _ = 1" ] `rejected` "'m' is a type constructor elsewhere, which lacks 1 argument here"
      [ "f : Functor a => a b -> Eq a", "f _ = 1" ] `rejected` "'Eq' is a class, not a type"
      [ "f : (Functor m, Eq m) => m Int -> Int", "f _ = 1" ] `rejected` "'Eq' is a class of types, but 'm' is a type constructor here"
      [ "f x = (x : Functor f => f Int) == x" ] `rejected` "would escape its scope"
      [ "f : Functor m => m Int -> Bool", "f x = x == x" ] `rejected` "this needs an instance of 'Eq' for m Int"
    it "combines the effects of what it is used for" $ do
      let types src = map (Map.fromList . checkedDefinitions) (checkProgram "t" (T.unlines (src <> [ "main = 1" ])))
          typed src t = (types src <&> map renderScheme . Map.lookup "f") `shouldBe` Right (Just t)
          each = [ "each : Monad m => [a] -> (a -> m b) -> m ()", "each [] _ = pure ()", "each (x :: xs) g = g x >>= \\_ -> each xs g" ]
      [ "f out h = consolePrint out \"\" >>= \\_ -> llmComplete h [] >>= \\_ -> pure 1" ] `typed` "forall a. Handle Console -> Handle Llm -> Eff {Console, Llm | a} Int"
      (each <> [ "f out h xs = each xs (consolePrint out) >>= \\_ -> each xs (\\_ -> llmComplete h [])" ])
        `typed` "forall a. Handle Console -> Handle Llm -> [String] -> Eff {Console, Llm | a} ()"
      [ "say : Handle Console -> Eff {Console} ()", "say out = consolePrint out \"\"", "twice m = m >>= \\_ -> m"
        , "f : Handle Console -> Handle Llm -> Eff {Console, Llm} ()", "f out h = twice (say out) >>= \\_ -> twice (llmComplete h []) >>= \\_ -> pure ()" ]
        `typed` "Handle Console -> Handle Llm -> Eff {Console, Llm} ()"
      [ "f : Handle Console -> Handle Llm -> Eff {Console} ()", "f out h = llmComplete h [] >>= \\_ -> consolePrint out \"\"" ] `rejected` "the effect Llm is not allowed here"
    it "never takes a row of effects for a type" $
      [ "g : m a b -> a", "g x = g x", "f h = g (llmComplete h [])" ] `rejected` "type mismatch"

  describe "do" $ do
    it "works for every monad" $ do
      [ "main = show (do", "  x <- [1, 2]", "  let y = x * 10", "  z <- [x, y]", "  pure (z + 1))" ] `gives` "[2, 11, 3, 21]"
      [ "add : Maybe Int -> Maybe Int -> Maybe Int", "add a b = do", "  x <- a", "  y <- b", "  Just (x + y)"
        , "main = show (add (Just 1) (Just 2), add (Just 1) Nothing)" ] `gives` "(Just 3, Nothing)"
      [ "both a b = do", "  x <- a", "  y <- b", "  pure (x, y)"
        , "main = show (both [1] ['a', 'b'], both (Just 1) (Just 2), both (Err \"e\" : Result String Int) (Ok 1))" ]
        `gives` "([(1, 'a'), (1, 'b')], Just (1, 2), Err \"e\")"
    it "works for a program's own monad" $
      [ "data State s a = State (s -> (a, s))", "run (State f) s = f s"
        , "instance Functor (State s) where", "  map f m = State (\\s -> case run m s of", "    (a, t) -> (f a, t))"
        , "instance Pointed (State s) where", "  pure a = State (\\s -> (a, s))"
        , "instance Applicative (State s) where", "  mf <*> m = mf >>= \\f -> map f m"
        , "instance Monad (State s) where", "  m >>= f = State (\\s -> case run m s of", "    (a, t) -> run (f a) t)"
        , "next = State (\\n -> (n, n + 1))"
        , "main = show (run (do", "  a <- next", "  _ <- next", "  b <- next", "  pure [a, b]) 5)" ] `gives` "([5, 7], 8)"
    it "is just its expression if there is nothing to sequence" $
      [ "main = do", "  let x = 1", "  show x" ] `gives` "1"
    it "always means the prelude's >>=" $
      [ "import Prelude hiding ((>>=))", "a >>= b = 1", "main = show (do", "  x <- Just 1", "  pure (x + (x >>= x)))" ] `gives` "Just 2"
    it "keeps to the scope of each statement" $ do
      [ "f x = do", "  x <- Just (x + 1)", "  let y = x * 2", "  x <- Just (x + y)", "  pure (x, y)", "main = show (f 1)" ] `gives` "Just (6, 4)"
      [ "f = do", "  y <- Just x", "  x <- Just 1", "  pure y", "main = \"\"" ] `rejected` "variable not in scope: 'x'"
    it "reports the statement that doesn't fit" $ do
      [ "f : Handle Console -> Handle Llm -> Eff {Console} ()", "f out h = do", "  consolePrint out \"a\"", "  llmComplete h []", "  consolePrint out \"b\"" ]
        `rejected` "t:4:3: error:\n  the effect Llm is not allowed here"
      [ "f : Handle Console -> Bool -> Eff {} ()", "f out b = case b of", "  True -> pure ()", "  False -> do", "    consolePrint out \"a\"", "    pure ()" ]
        `rejected` "t:5:5: error:\n  the effect Console is not allowed here"
      [ "f : Maybe Int -> Result String Int -> Maybe Int", "f m r = do", "  x <- m", "  y <- r", "  pure (x + y)" ] `rejected` "t:4:8: error:\n  type mismatch"
    it "doesn't throw away a result without saying so" $ do
      let dropping first' = [ "f : Handle Llm -> Eff {Llm} ()", "f h = do", "  " <> first' <> "llmComplete h []", "  pure ()", "main = \"\"" ]
      dropping "" `rejected` "t:3:3: error:\n  this statement throws away its result, of the type Result LlmError String\n  (write '_ <- ' in front"
      dropping "_ <- " `gives` ""
      [ "f = do", "  [1, 2]", "  [()]", "main = show f" ] `rejected` "of the type Int"
      [ "f = do", "  [(), ()]", "  [3]", "main = show f" ] `gives` "[3, 3]"
    it "takes a result of any type for one that can't be thrown away" $ do
      let each first' = [ "each : Monad m => [a] -> (a -> m b) -> m ()", "each [] _ = pure ()", "each (x :: xs) g = do", "  " <> first' <> "g x", "  each xs g"
                        , "main = show (each [1, 2] Just)" ]
      each "" `rejected` "t:4:3: error:\n  this statement throws away its result, of the type b"
      each "_ <- " `gives` "Just ()"
    it "takes the result of a statement to be () if nothing else says what it is" $ do
      [ "f = do", "  Nothing", "  Just 1", "main = show f" ] `gives` "Nothing"
      [ "f : Int -> Result String Int", "f n = do", "  if n < 0 then Err \"negative\" else pure ()", "  pure n", "main = show (f 1, f (0 - 1))" ]
        `gives` "(Ok 1, Err \"negative\")"
    it "needs patterns that always match" $
      [ "f = do", "  Just x <- Just (Just 1)", "  Just x", "main = show f" ] `rejected` "t:2:3: error:\n  non-exhaustive patterns in a '<-' of a do block: not matched: Nothing"

  describe "deriving" $ do
    let shape = [ "data Shape a = Circle a | Rect Int (Shape a) | Empty | a :+ Int deriving (Eq, Ord, Show)" ]
    it "compares constructors in their order, and then what is in them" $
      (shape <> [ "xs = zip [1, 2, 3, 4, 5, 6, 7, 8] [Circle 1, Circle 2, Rect 0 Empty, Rect 1 (Circle 9), Rect 1 Empty, Empty, 0 :+ 5, 1 :+ 2]"
                , "agree (i, x) (j, y) = (x == y) == (i == j) && compare x y == compare i j && (x < y) == (i < j) && (x >= y) == (i >= j)"
                , "main = show (all (\\a -> all (agree a) xs) xs)" ]) `gives` "True"
    it "shows a value as it would be written" $ do
      (shape <> [ "main = show [Circle (-1), Rect (-2) (Rect 3 Empty), 4 :+ 5]" ]) `gives` "[Circle (-1), Rect (-2) (Rect 3 Empty), 4 :+ 5]"
      [ "data P = P { x : Int, y : Maybe Int } deriving (Show)", "main = show (Just (P 1 (Just 2)))" ] `gives` "Just P { x = 1, y = Just 2 }"
      [ "main = show \"a\\\"b\\\\\\n\\u{1}'\" <> show '\\''" ] `gives` "\"a\\\"b\\\\\\n\\u{1}'\"'\\''"
    it "asks only for the instances that the fields need" $ do
      [ "data T f a = T a (U a) deriving (Eq)", "data U a = U (Maybe a) (T Char a) | V deriving (Eq)", "data N = N"
        , "t : T N Int", "t = T 1 V", "main = show (t == t)" ] `gives` "True"
      [ "data F = F (Int -> Int) deriving (Eq)" ] `rejected` "functions have no instance of 'Eq'"
      [ "data N = N", "data T a = T a N deriving (Show)" ] `rejected` "the type 'N' has no instance of 'Show'\n  (add it where the type is declared: deriving (Show))"
    it "is only for some classes" $
      [ "data T = T deriving (Semigroup)" ] `rejected` "instances of 'Semigroup' can't be derived"

  describe "the prelude's instances" $ do
    it "compare long values without a deep stack" $ do
      [ "main = show (replicate 1000000 1 == replicate 1000000 1, compare (replicate 1000000 'a') (replicate 1000001 'a'))" ] `gives` "(True, LT)"
      [ "data L = N | C Int L deriving (Eq, Ord)", "long : Int -> L -> L", "long n l = if n == 0 then l else long (n - 1) (C n l)"
        , "main = show (long 1000000 N == long 1000000 N, compare (long 1000000 N) (long 1000000 (C 1 N)))" ] `gives` "(True, LT)"
      [ "main = show (stringLength (show (replicate 100000 1)), stringLength (show (pack (replicate 100000 'a'))))" ] `gives` "(300000, 100002)"
    it "join strings and lists" $
      [ "twice x = x <> x", "main = twice \"ab\" <> show (twice [1])" ] `gives` "abab[1, 1]"
    it "leave out what must not be looked into" $ do
      [ "f : Handle i -> String", "f h = show h" ] `rejected` "the type 'Handle' has no instance of 'Show'"
      [ "f h = consolePrint h \"\" == consolePrint h \"\"" ] `rejected` "the type 'Eff' has no instance of 'Eq'"
      [ "f a b = primEq a b" ] `rejected` "primEq"
