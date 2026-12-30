{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Programs for testing type checkers. Every expression is made for a type, so most programs are right, and
-- 'spoiled' then makes a mistake in one.
module Primordial.SelfHosted.Typed
  ( cornerPrograms
  , genTyped
  , spoiled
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

-- | What the variables of a type have to be for it to be another one.
matching :: Ty -> Ty -> Maybe (Map Text (Either Row Ty))
matching = \this that -> execStateT (go this that) Map.empty
  where
    go this that = case (this, that) of
      (Any v, t)                -> bind v (Right t)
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

-- | What every program begins with, and its types.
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
cornerPrograms = map (T.unlines . (fst basis <>)) corners

-- | A program with some definitions.
genTyped :: Gen Text
genTyped = do
  n    <- choose (1, 4 :: Int)
  sigs <- for [1 .. n] $ \i -> do
    vs     <- sublistOf ["a", "b"]
    t      <- choose (0, 2) >>= \k -> foldr (:->) <$> genTy vs 2 <*> vectorOf k (genTy vs 2)
    signed <- frequency [(2, pure True), (1, pure False)]
    pure ("f" <> show i, t, signed)
  let known = [ (f, open t) | (f, t, _) <- sigs ] <> snd basis
  defs <- for sigs $ \(f, t, signed) ->
    ([ f <> " : " <> written t | signed ] <>) <$> genDefinition 3 "" known f t
  more <- frequency [(3, pure []), (1, elements corners)]
  pure (T.unlines (fst basis <> concat defs <> more))
  where
    open = \case
      Var v    -> Any v
      s :-> t  -> open s :-> open t
      Con c ts -> Con c (map open ts)
      Io r t   -> Io r (open t)
      Any v    -> Any v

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
  , ["g m = chain (say 1) (\\_ -> chain m (\\_ -> query \"\"))", "h : Io {Con} ()", "h = g (say 2)"], ["g f = chain (f 1) (\\x -> chain (f x) (\\y -> f (x + y)))"]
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
  ]
  where
    several between = T.intercalate between [ "x" <> show i | i <- [1 .. 30 :: Int] ]
    store        = "store : Io {Db} ()"

-- | The equations of a function of a type, each line with something in front of it.
genDefinition :: Int -> Text -> Known -> Text -> Ty -> Gen [Text]
genDefinition n indent known f t = do
  k <- choose (0, arity t)
  let (args, result) = splitAt' k t
  equations <- frequency [(3, pure (1 :: Int)), (if k > 0 then 1 else 0, pure 2)]
  concat <$> for [1 .. equations] (\_ -> do
    (ps, vars) <- patterns args
    (extra, own) <- frequency
      [ (4, pure ([], []))
      , (if n > 1 then 1 else 0, do
          u  <- genTy [] 1
          ls <- genDefinition (n - 2) (indent <> "    ") (vars <> known) "w" u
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
patterns :: [Ty] -> Gen ([Text], Known)
patterns ts = do
  names <- shuffle [ T.singleton c <> d | c <- ['m' .. 'z'], d <- ["", "1"] ]
  evalStateT ((\rs -> (map fst rs, concatMap snd rs)) <$> traverse (pat (2 :: Int)) ts) names
  where
    variable t = state (\ns -> (headDef "x" ns, drop 1 ns)) <&> \v -> (v, [(v, t)])
    pat n t = do
      k <- lift (choose (0, 9 :: Int))
      if n <= 0 || k < 4 then variable t else if k == 4 then pure ("_", []) else if k == 5
        then (\(v, b) (p, bs) -> ("(" <> v <> "@(" <> p <> "))", b <> bs)) <$> variable t <*> pat (n - 1) t
        else case t of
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
        Con "Int" []     -> [ (3, (\a o b -> "(" <> a <> " " <> o <> " " <> b <> ")") <$> sub int <*> elements ["+", "-", "*", "`div`"] <*> sub int), (1, (\a -> "(-" <> a <> ")") <$> sub int) ]
        Con "Bool" []    -> [(3, genTy [] 1 >>= \u -> (\a o b -> "(" <> a <> " " <> o <> " " <> b <> ")") <$> sub u <*> elements ["==", "<"] <*> sub u), (1, (\a b -> "(" <> a <> " && " <> b <> ")") <$> sub bool <*> sub bool)]
        Con "[]" [u]     -> [ (3, (\es -> "[" <> T.intercalate ", " es <> "]") <$> (choose (1, 3) >>= \k -> vectorOf k (sub u))), (2, (\a b -> "(" <> a <> " :: " <> b <> ")") <$> sub u <*> sub t) ]
        Con "(,)" us     -> [(8, (\es -> "(" <> T.intercalate ", " es <> ")") <$> traverse sub us)]
        Con "Pair" [u, v] -> [ (3, (\a b -> "(Pair { two = " <> b <> ", one = " <> a <> " })") <$> sub u <*> sub v), (2, (\p b -> "(" <> p <> " { two = " <> b <> " })") <$> sub t <*> sub v) ]
        Con "Point" []   -> [(2, (\p a -> "(" <> p <> " { one = " <> a <> " })") <$> sub t <*> sub int)]
        Io r u           -> [(6, do
          v  <- genTy [] 1
          -- Each of the two can have fewer effects.
          a  <- expr (n - 1) known (Io r v)
          (ps, vars) <- patterns [v]
          b  <- expr (n - 1) (vars <> known) (Io r u)
          pure ("(chain " <> a <> " (\\" <> T.concat ps <> " -> " <> b <> "))"))]
        _                -> []
  where
    sub u = expr (n - 1) known u
    simple = case [ x | (x, u) <- known, isJust (matching u t) , x /= "anything" ] of
      []      -> literal
      xs@(_ : _) -> frequency [(2, elements (take 6 xs)), (3, literal)]
    literal = case t of
      Con "Int" []    -> elements ["1", "0x1f"]
      Con "Char" []   -> pure "'c'"
      Con "String" [] -> pure "\"s\""
      Con "Bool" []   -> elements ["True", "otherwise"]
      Con "[]" _      -> pure "[]"
      Con "Opt" _     -> pure "None"
      Con "()" []     -> pure "()"
      Con "Point" []  -> pure "(Point 1 \"p\")"
      a :-> _ | a == t -> pure "same"
      _ :-> u | n > negate 3 -> (\e -> "(\\_ -> " <> e <> ")") <$> expr (n - 1) known u
      Con "(,)" us | n > negate 3 -> (\es -> "(" <> T.intercalate ", " es <> ")") <$> traverse (expr (n - 1) known) us
      Io _ u | n > negate 3  -> (\e -> "(Ret " <> e <> ")") <$> expr (n - 1) known u
      _               -> pure "anything"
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
        es <- traverse (sub . replaced (Map.union m others)) args
        pure ("(" <> T.unwords (x : es) <> ")")
    lambda = case t of
      _ | arity t > 0 -> do
        k <- choose (1, arity t)
        let (args, r) = splitAt' k t
        (ps, vars) <- patterns args
        e <- expr (n - 1) (vars <> known) r
        pure ("(\\" <> T.unwords ps <> " -> " <> e <> ")")
      _ -> simple
    letIn = do
      u  <- genTy [] 1
      x  <- elements ["v", "l"]
      (ps, vars, w) <- frequency [(1, pure ([], [], u)), (1, genTy [] 1 >>= \a -> (\(ps, vars) -> (ps, vars, a :-> u)) <$> patterns [a])]
      d  <- expr (n - 1) (vars <> known) u
      e  <- expr (n - 1) ((x, w) : filter ((/= x) . fst) known) t
      pure ("(let " <> T.unwords (x : ps) <> " = " <> d <> " in " <> e <> ")")
    conditional = (\c a b -> "(if " <> c <> " then " <> a <> " else " <> b <> ")") <$> sub bool <*> sub t <*> sub t
    caseOf = do
      u <- genTy [] 2
      (ps, vars) <- patterns [u]
      (\x a -> "(case " <> x <> " of " <> T.concat ps <> " -> " <> a <> ")") <$> sub u <*> expr (n - 1) (vars <> known) t
    projection = elements [True, False] >>= \isFirst -> do
      u <- genTy [] 1
      let pair  = Con "Pair" (if isFirst then [t, u] else [u, t])
          -- Which record it is has to be known.
          noted = if closed t then " : " <> written pair else ""
      if closed t || not isFirst
        then (\p -> "(" <> p <> noted <> ")" <> (if isFirst then ".one" else ".two")) <$> sub pair
        else simple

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
