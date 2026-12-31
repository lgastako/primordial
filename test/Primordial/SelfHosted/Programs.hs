{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections     #-}

-- | Random programs for comparing compilers, as text. "Primordial.SelfHosted.Typed" has those whose types are right.
module Primordial.SelfHosted.Programs
  ( Files'
  , genFiles
  , genGrouping
  , genKinds
  , genNames
  , genOperators
  ) where

import Primordial.Prelude

import Test.QuickCheck ( Gen
                       , choose
                       , elements
                       , frequency
                       , oneof
                       , shuffle
                       , sublistOf
                       , suchThat
                       , vectorOf
                       )

import qualified Data.List as L
import qualified Data.Text as T

-- * Operators

-- | A small module with operator sequences. Many break a rule of the fixities, but all can be parsed.
genOperators :: Gen Text
genOperators = do
  top  <- fixityLines
  body <- frequency
    [ (4, ("x = " <>) <$> operation 3)
    , (1, (\p e -> "f (" <> p <> ") = " <> e) <$> pattern' 2 <*> operation 2)
    , (1, (\o e -> "a " <> o <> " b = a\ny = " <> e) <$> varOp <*> operation 2)
    , (1, (\e f w -> "x\n  | " <> e <> " = " <> f <> "\n  where\n    z = 1\n" <> T.unlines (map ("    " <>) w)) <$> operation 1 <*> operation 2 <*> fixityLines)
    , (1, (\e w f -> "x = do\n  y <- " <> e <> "\n  let\n    z = 1\n" <> T.unlines (map ("    " <>) w) <> "  " <> f) <$> operation 1 <*> fixityLines <*> operation 2)
    ]
  pure (T.unlines (top <> [body]))
  where
    fixityLines = choose (0, 2 :: Int) >>= \n -> vectorOf n $ do
      word <- elements ["infixl", "infixr", "infix"]
      p    <- choose (0, 9 :: Int)
      o    <- oneof [varOp, conOp]
      pure (word <> " " <> show p <> " " <> o)

    varOp = elements ["+", "-", "*", "<>", "==", "&&", "||", "$", ".", "<+>", "++", "`div`", "`f`", ">>="]
    conOp = elements ["::", ":+", ":|", "`Con`"]
    anyOp = frequency [(8, varOp), (3, conOp), (1, pure "S.<+>"), (1, pure "`S.f`")]

    -- Short ones are often right, long ones rarely.
    sequenceOf operator item = do
      n    <- frequency [(3, choose (0, 2)), (2, choose (3, 6 :: Int))]
      x    <- item
      rest <- vectorOf n ((\o y -> " " <> o <> " " <> y) <$> operator <*> item)
      pure (T.concat (x : rest))

    operation :: Int -> Gen Text
    operation n = sequenceOf anyOp $ frequency [(6, operand n), (1, ("-" <>) <$> operand n)]

    operand n
      | n <= 0    = elements ["a", "b", "1", "f x", "Con"]
      | otherwise = frequency
          [ (8, operand 0)
          , (1, (\e -> "(" <> e <> ")") <$> operation (n - 1))
          , (1, (\e f -> "[" <> e <> ", " <> f <> "]") <$> operation (n - 1) <*> operation (n - 1))
          , (1, (\e -> "g m.a { b = " <> e <> " }") <$> operation (n - 1))
          , (1, (\p e -> "(\\(" <> p <> ") -> " <> e <> ")") <$> pattern' (n - 1) <*> operation (n - 1))
          , (1, (\e f g -> "(if " <> e <> " then " <> f <> " else " <> g <> ")") <$> operation (n - 1) <*> operation (n - 1) <*> operation (n - 1))
          , (1, (\o e -> "(let infixr 6 " <> o <> " in " <> e <> ")") <$> varOp <*> operation (n - 1))
          , (1, (\p e -> "(case a of " <> p <> " -> " <> e <> ")") <$> pattern' (n - 1) <*> operation (n - 1))
          ]

    pattern' :: Int -> Gen Text
    pattern' n = sequenceOf conOp $ if n <= 0 then elements ["a", "_", "1", "Con b"] else frequency
      [ (4, pattern' 0 >>= \p -> pure ("(" <> p <> ")")), (4, elements ["a", "_", "2"]), (1, (\p -> "w@(" <> p <> ")") <$> pattern' (n - 1))
      , (1, (\p -> "[" <> p <> "]") <$> pattern' (n - 1)), (1, (\p -> "R { q = " <> p <> " }") <$> pattern' (n - 1)) ]

-- | A program that shows how some operator sequences are grouped, as numbers: each operator makes another one of its operands. No
-- rule of the fixities is broken. Constructors are shown as they are.
genGrouping :: Gen Text
genGrouping = do
  levels    <- vectorOf (length ops) (choose (0, 9 :: Int))
  conLevels <- vectorOf (length conOps) (choose (0, 9 :: Int))
  let table = L.zip3 [2 :: Int ..] ops levels
  numbers   <- vectorOf 12 (sequenceOf [ (o, p) | (_, o, p) <- table ] ["a", "b", "3", "f 4", "(-5)"] True)
  trees     <- vectorOf 4 (sequenceOf (zip conOps conLevels) ["C 1", "C a", "D"] False)
  inner     <- sequenceOf [("+", 5), ("*", 5)] ["a", "7"] False
  pure . T.unlines $
    [ "import Prelude hiding (" <> T.intercalate ", " [ if isName o then T.filter (/= '`') o else "(" <> o <> ")" | o <- ops, o `notElem` ["<+>", "`g`"] ] <> ")" ]
    -- Two that are equally strong have to group the same way.
    <> [ fixity p <> " " <> o | (_, o, p) <- table ] <> [ fixity p <> " " <> o | (o, p) <- zip conOps conLevels ]
    <> [ "x " <> o <> " y = mixed " <> show i <> " x y" | (i, o, _) <- table ]
    <> [ "mixed : Int -> Int -> Int -> Int", "mixed k x y = ((x Prelude.* 31) Prelude.+ (y Prelude.* 17) Prelude.+ k) `Prelude.mod` 1000003", "a = 1", "b = 2", "f x = mixed 1 x x", "data T = C Int | D" <> T.concat [ " | T " <> o <> " T" | o <- conOps ] <> " deriving (Show)"
       , "main = ([" <> T.intercalate ", " numbers <> "], show [" <> T.intercalate ", " trees <> "], let", "    infixr 5 +, *", "    x + y = mixed 98 x y", "    x * y = mixed 99 x y", "  in " <> inner <> ")" ]
  where
    ops, conOps :: [Text]
    ops    = ["+", "-", "*", "<+>", "<>", "++", "`div`", "`g`", "$"]
    conOps = [":+", ":|", ":-"]
    isName = T.isPrefixOf "`"
    fixity :: Int -> Text
    fixity p = (if even p then "infixl " else "infixr ") <> show p
    -- A minus sign can only follow what is weaker than it, and come before what isn't infixr 6, which there isn't.
    sequenceOf :: [(Text, Int)] -> [Text] -> Bool -> Gen Text
    sequenceOf operators operands minus = do
      n     <- choose (2, 7 :: Int)
      x     <- elements operands
      begin <- if minus then elements ["", "", "-"] else pure ""
      rest  <- vectorOf n $ do
        (o, p) <- elements operators
        y      <- elements operands
        sign   <- if minus && p < 6 then elements ["", "", " -"] else pure ""
        pure (" " <> o <> sign <> " " <> y)
      pure (begin <> x <> T.concat rest)

-- * Names

-- | How programs are made.
data Style = Style
  { careful :: Bool    -- ^ whether there should be no mistakes
  , usable  :: [Text]  -- ^ what the imported modules are called here
  , locals  :: [Text]  -- ^ variables in scope
  , tyVars  :: [Text]  -- ^ type variables in scope
  }

-- | Several small modules that import each other. They use the same few names for everything, so that in the
-- careless ones much is ambiguous, private, missing, repeated or in the wrong place. Others are right, or
-- right but for a few declarations.
genNames :: Gen Text
genNames = do
  (isCareful, spoiled) <- elements [(True, False), (True, True), (False, True)]
  others  <- frequency $ (1, pure []) : (6, sublistOf ["A", "B", "C"]) :
    careless isCareful [(1, pure ["A", "B", "A"]), (1, elements [["Map"], ["B", "Prelude"], ["Main"]])]
  header  <- frequency $ (5, pure []) : (1, (: []) <$> genHeader isCareful "Main") : careless isCareful [(1, (: []) <$> genHeader isCareful "A")]
  body    <- genBody isCareful others
  extra   <- if spoiled then genMistakes else pure []
  rest    <- for (zip [1 ..] others) $ \(i, n) -> do
    h <- genHeader isCareful n
    -- Mostly only those after it, or nearly everything would be a circle.
    b <- frequency ((6, pure (drop i others)) : careless isCareful [(1, pure others)]) >>= genBody isCareful
    pure (h : b)
  pure (T.unlines (header <> body <> extra <> concat rest))

-- | Choices that can be mistakes.
careless :: Bool -> [a] -> [a]
careless isCareful choices = if isCareful then [] else choices

genHeader :: Bool -> Text -> Gen Text
genHeader isCareful n = do
  -- A type can be listed twice, with its constructors and without.
  es <- frequency $ (3, elements [["f", "g", "h", "T(..)", "R(..)", "K(..)", "(<+>)"], ["T", "f", "g", "h", "R", "T(..)", "K(..)", "R(..)", "(<+>)"]]) :
    careless isCareful [(3, choose (0, 6) >>= \k -> vectorOf k genEntity)]
  pure ("module " <> n <> " (" <> T.intercalate ", " es <> ") where")

genEntity :: Gen Text
genEntity = frequency
  [ (8, elements ["f", "g", "h", "(<+>)", "T", "T(..)", "R(..)", "K(..)", "K", "S"])
  , (2, elements ["D", "D(..)", "m", "map", "Maybe(..)", "Maybe", "Eq", "(<>)", "S(..)", "(:+)", "Bool(..)", "ord", "primEq"]) ]

genBody :: Bool -> [Text] -> Gen [Text]
genBody isCareful others = do
  k  <- choose (0, 3)
  -- With what each module is called here.
  (is, names) <- if isCareful
    then unzip <$> for others (\n -> elements
      [ ("import " <> n, n), ("import " <> n, n), ("import " <> n <> " ()", n), ("import " <> n <> " as " <> n <> "2", n <> "2") ])
    else (\is' -> (is', others)) <$> vectorOf k genImport
  n  <- choose (1, 6)
  -- What headers list has to be there.
  let basic = ["f = 1", "g = 2", "h = 3", "a <+> b = f", "data T a = D | E a", "data R = R { x : Int, y : Int }", "class K a where", "  m : a -> Int"]
      style = Style isCareful (if isCareful then names else []) [] []
  ds <- for [1 .. n] (genDecl style)
  basic' <- if isCareful then pure basic else elements [basic, []]
  pure (is <> basic' <> concat ds)
  where
    genImport = do
      m     <- frequency ([ (4, pure n) | n <- others ] <> [(2, pure "Prelude"), (1, elements ["Map", "Set", "Handlers", "A", "Missing"])])
      alias <- frequency [(4, pure ""), (1, (" as " <>) <$> elements ["S", "A", "Prelude"])]
      es    <- choose (0, 4) >>= \k -> vectorOf k genEntity
      items <- frequency
        [ (3, pure ""), (if m == "Prelude" then 1 else 4, pure (" (" <> T.intercalate ", " es <> ")"))
        , (if m == "Prelude" then 6 else 1, pure (" hiding (" <> T.intercalate ", " es <> ")")) ]
      pure ("import " <> m <> alias <> items)

-- | Declarations that are wrong, whatever else there is.
genMistakes :: Gen [Text]
genMistakes = (\k -> concat . take k) <$> choose (1, 3) <*> shuffle
  [ ["w1 = 1", "w2 = 2", "w1 = 3", "w1 = 4"], ["w3 : Int"], ["w4 : Int", "w4, w4 : Missing", "w4 = 1"], ["w5 a = 1", "w5 = 2", "w5 a b = 3"]
  , ["w6 a a = a"], ["w7 (E a b) = a"], ["w8 (R a) = nope"], ["w9 (Just) = 1"], ["w10 (D a, E a) = b"], ["w11 (True { x = b }) = 1"], ["w12 (a :: b :: a) = 1"]
  , ["w13 = \\a (b, a) -> c"], ["w14 = let a = 1", "          b : Int", "          a = c", "      in b"], ["w15 = case 1 of", "  a | b -> c", "    where", "      b = d", "  _ -> a"]
  , ["w16 = 9223372036854775808"], ["w17 = -9223372036854775808"], ["w18 9223372036854775808 = 1 - 9223372036854775808"]
  , ["w19 = do", "  a <- a", "  (b, b) <- a", "  let c = d", "      d = c", "  let c = 1", "      c = 2", "  e"]
  , ["w20 = nope <-> (1 `nope` 2) :- 3"], ["w21 = (1 : Missing a)"], ["w22 : Missing a => a", "w22 = 1"], ["w23 = Missing { x = nope }"], ["w24 (Missing { x = 1 }) = 1"]
  , ["w25 a", "  | b = c", "  | a = b", "  where", "    b = c", "    b = a"], ["w26 = nope { x = nope }.x"], ["w27 = [nope, (nope, if nope then nope else -nope)]"]
  , ["data T = W1"], ["data W2 = W2 | W3 | W2"], ["data W4 a b a b = W4 a"], ["data W5 = W5 a (List b)"], ["data W6 = W6 { x : Int, y : a, x : Int }"]
  , ["data W7 = W7 { x : Int } | W8 | W9 { x : Int }"], ["data W10 = W10 deriving (Eq, Nope, Nope)"], ["data W11 {r} = W11 (Eff {T, Nope | r} (Eff {T | s} ()))"]
  , ["type W12 = Int", "type W12 = Bool"], ["data W13 = D", "class W13 a where", "  w : a"], ["type W14 a a = (a, b)"], ["type W15 = [W16]", "type W17 = W15 -> Int", "type W16 = Eff {W17} ()"]
  , ["type W18 = W18"]
  , ["class W20 a"], ["class (Eq a, Eq b, Nope a, Eq [a]) => W21 a"], ["class W22 a where", "  w1, w22 : Int", "  w23 = 1"], ["class W24 a where", "  m : a", "  m : a -> a", "  m = nope", "  f : a", "  m a = 1"]
  , ["class W25 a where", "  infixl 3 <+>", "  w25 : Eq b => (a, b)", "  w25 a = 1", "  w25 = 1"]
  , ["class W26 a where", "  w26 : Eff {T | a} ()"]  -- this one is right: it mentions a
  , ["instance K (T a) where", "  m : Int", "  m a a = 1", "  g = 1", "  m a = 1"], ["instance (Eq a, Nope b) => K (T b) where", "  m = nope"], ["instance Nope T where", "  infixl 3 <+>"], ["instance K Nope where", "  m a = 1", "  m = a"]
  ]

-- | A name of one of the modules that can be used, if there is one.
named :: Style -> [Text] -> [(Int, Gen Text)]
named style names = [ (2, (\m n -> m <> "." <> n) <$> elements (usable style) <*> elements names) | not (null (usable style)) ]

-- | One of the declarations of a module. The careful ones have the number in their names.
genDecl :: Style -> Int -> Gen [Text]
genDecl style i = frequency $
  [ (6, do
      f         <- defined
      ps        <- few' style
      (ws, own) <- genWhere
      e         <- expr (binding own (binding (concatMap snd ps) style)) 3
      ws'       <- ws (binding own (binding (concatMap snd ps) style))
      pure ([f <> " " <> T.unwords (map fst ps) <> " = " <> e] <> ws'))
  , (1, (\f c e d -> [f, "  | " <> c <> " = " <> e, "  | otherwise = " <> d]) <$> defined <*> expr style 1 <*> expr style 2 <*> expr style 1)
  , (3, (\f t e -> [f <> " : " <> t] <> [ f <> " = " <> e | careful style ]) <$> defined <*> signature <*> expr style 1)
  , (2, (\t u cls -> ["data " <> own' "T" <> " a = " <> own' "D" <> " " <> t <> " | " <> own' "E" <> " " <> u <> " | a :+" <> plus <> " Int" <> cls])
          <$> ty ["a"] 0 <*> ty ["a"] 0 <*> deriv)
  , (2, (\t cls -> ["data " <> own' "R" <> " = " <> own' "R" <> " { x : " <> t <> ", y : Int }" <> cls]) <$> ty [] 1 <*> deriv)
  , (1, pure ["data " <> own' "Q" <> " = " <> own' "Q" <> " { x : Int }"])
  , (1, (\t -> ["type " <> own' "S" <> " = " <> t]) <$> ty [] 2)
  , (1, (\c t e -> ["class " <> c <> " a => " <> own' "K" <> " a where", "  " <> own' "m" <> " : a -> " <> t, "  " <> own' "m" <> " _ = " <> e])
          <$> className style <*> ty ["a"] 1 <*> expr style 1)
  , (2, (\c t f e -> ["instance " <> c <> " " <> t <> " where", "  " <> f <> " = " <> e])
          <$> (if careful style then pure "K" else className style)
          <*> elements (["(T a)", "R", "Int", "[a]", "(Maybe a)", "(a, b)"] <> careless (careful style) ["A.R", "(S.T a)"]) <*> variable style <*> expr style 1)
  ] <> careless (careful style) [ (1, (\e -> ["infixr 5 <+>", "a <+> b = " <> e]) <$> expr style 2) ]
  where
    own' :: Text -> Text
    own' n    = if careful style then n <> show i else n
    plus :: Text
    plus      = if careful style then T.replicate i "+" else ""
    defined   = if careful style then pure ("f" <> show i) else variable style
    ty vs     = type' style { tyVars = vs }
    deriv     = elements (["", " deriving (Eq)", " deriving (Eq, K)"] <> careless (careful style) [" deriving (A.K)"])
    signature = (<>) <$> frequency [(3, pure ""), (1, (<> " a => ") <$> className style)] <*> ty ["a", "b"] 2
    -- Given what is in scope in it, and what it defines.
    genWhere  = frequency
      [ (4, pure (const (pure []), []))
      , (1, (\f -> (\inner -> (\e t -> ["  where", "    " <> f <> " = " <> e, "    g : " <> t, "    g = 1"]) <$> expr inner 1 <*> ty ["a"] 1, [f, "g"])) <$> elements ["f", "h", "a"]) ]

binding :: [Text] -> Style -> Style
binding vs style = style { locals = vs <> locals style }

className :: Style -> Gen Text
className style = frequency $
  [(5, elements ["Eq", "K", "K", "Prelude.Eq", "Ord"])] <> named style ["K"] <> careless (careful style) [(1, elements ["A.K", "T"])]

-- | Patterns that bind different variables, if that matters.
few' :: Style -> Gen [(Text, [Text])]
few' style = (choose (0, 2) >>= \n -> vectorOf n (pat style)) `suchThat` \ps ->
  not (careful style) || (let vs = concatMap snd ps in ordNub vs == vs)

variable :: Style -> Gen Text
variable style = elements (["f", "g", "h", "m", "x"] <> careless (careful style) ["map"])

used :: Style -> Gen Text
used style = frequency $
  [(12, elements (["f", "g", "h", "map", "not", "ord", "m"] <> locals style <> locals style <> careless (careful style) ["a", "b", "x"])), (1, elements ["Prelude.map", "Prelude.ord"])]
  <> named style ["f", "g", "m"] <> careless (careful style)
    [(2, elements ["A.f", "B.g", "S.h", "Prelude.f", "Map.insert", "Z.f", "T.f", "primEq", "Prelude.primEq"])]

con :: Style -> Gen Text
con style = frequency $
  [(8, elements ["D", "E", "R", "Just", "True", "Nothing"]), (1, elements ["Prelude.Just", "Prelude.True"])]
  <> named style ["D", "R"] <> careless (careful style) [(1, elements ["Q", "Missing"]), (2, elements ["A.D", "B.R", "S.D"])]

type' :: Style -> Int -> Gen Text
type' style n
  | n <= 0    = frequency $ [(6, elements (["Int", "T", "R", "K", "String", "Bool"] <> tyVars style <> careless (careful style) ["a", "S"])), (1, pure "Prelude.Int")]
      <> named style ["T", "R"] <> careless (careful style) [(1, elements ["A.T", "B.R", "Z.T", "Missing"])]
  | otherwise = frequency
      [ (3, type' style 0)
      , (1, (\a b -> "(" <> a <> " -> " <> b <> ")") <$> sub <*> sub)
      , (1, (\a b -> "(" <> a <> " " <> b <> ")") <$> elements (["T", "Maybe"] <> tyVars style <> careless (careful style) ["A.T", "f"]) <*> sub)
      , (1, (\a -> "[" <> a <> "]") <$> sub)
      , (1, (\a b -> "(" <> a <> ", " <> b <> ")") <$> sub <*> sub)
      , (1, elements (["(Eff {Llm, Console} ())"] <> [ "(Eff {T | " <> v <> "} Int)" | v <- tyVars style ]
          <> careless (careful style) ["(Eff {A.T | r} Int)", "(Eff {T} a)", "(Eff {Llm, Console | r} ())"])) ]
  where
    sub = type' style (n - 1)

-- | A pattern, and the variables in it.
pat :: Style -> Gen (Text, [Text])
pat style = frequency $
  [ (5, elements [("a", ["a"]), ("b", ["b"]), ("x", ["x"]), ("f", ["f"]), ("_", []), ("1", [])])
  , (2, (\c (p, vs) -> ("(" <> c <> " " <> p <> ")", vs)) <$> unary <*> elements [("a", ["a"]), ("h", ["h"]), ("_", [])])
  , (1, (\p q -> ("(" <> p <> ", " <> q <> ")", [p])) <$> elements ["a", "m"] <*> constant)
  , (1, (\p -> ("g@[" <> p <> "]", ["g"])) <$> constant)
  , (1, pure ("(a :: b)", ["a", "b"]))
  , (2, elements [("(R { x = a })", ["a"]), ("(R { x, y })", ["x", "y"]), ("(R { y = 1, x = h })", ["h"])]) ] <> careless (careful style)
  [ (1, elements [("(a :+ b)", ["a", "b"]), ("(a A.:+ b)", ["a", "b"])])
  , (1, (\c fs -> ("(" <> c <> " { " <> fs <> " })", [])) <$> elements ["R", "Q", "A.R", "D"] <*> elements ["x = a", "z = 1", "x = 1, x = 2"]) ]
  where
    unary    = if careful style then elements ["E", "Just", "Prelude.Just"] else con style
    constant = if careful style then elements ["D", "Nothing", "True", "Prelude.True"] else con style

expr :: Style -> Int -> Gen Text
expr style n
  | n <= 0    = frequency [(5, used style), (2, con style), (1, elements ["1", "\"s\"", "'c'"])]
  | otherwise = frequency $
      [ (4, expr style 0)
      , (3, (\f x -> "(" <> f <> " " <> x <> ")") <$> sub <*> sub)
      , (3, (\l o r -> "(" <> l <> " " <> o <> " " <> r <> ")") <$> sub <*> operator <*> sub)
      , (1, (\e -> "(-" <> e <> ")") <$> sub)
      , (1, (\a b -> "(" <> a <> ", " <> b <> ")") <$> sub <*> sub)
      , (1, (\a b -> "[" <> a <> ", " <> b <> "]") <$> sub <*> sub)
      , (2, pat style >>= \(p, vs) -> (\e -> "(\\" <> p <> " -> " <> e <> ")") <$> within vs)
      , (2, do
          f       <- variable style
          (p, vs) <- pat style
          e       <- expr (binding (f : vs) style) (n - 1)
          b       <- expr (binding [f] style) (n - 1)
          pure ("(let " <> f <> " " <> p <> " = " <> e <> " in " <> f <> " " <> b <> ")"))
      , (1, (\c t e -> "(if " <> c <> " then " <> t <> " else " <> e <> ")") <$> sub <*> sub <*> sub)
      , (2, pat style >>= \(p, vs) -> (\e b -> "(case " <> e <> " of " <> p <> " -> " <> b <> ")") <$> sub <*> within vs)
      , (1, doBlock)
      , (1, (\e t -> "(" <> e <> " : " <> t <> ")") <$> sub <*> type' style { tyVars = ["a", "b"] } 1)
      , (2, (\e f -> "(" <> e <> ")" <> f) <$> sub <*> elements [".x", ".y", ".z", ".x.y"])
      , (2, (\e fs -> "(R { " <> T.replace "E" e fs <> " })") <$> sub <*> elements ["x = E, y = 1", "y = E, x = 2"])
      , (2, (\v e fs -> "(" <> v <> " { " <> T.replace "E" e fs <> " })") <$> elements (["f"] <> locals style) <*> sub <*> elements ["x = E", "y = E, x = 2"])
      ] <> [ (1, elements ["(R { x, y = x })", "(x { x })"]) | "x" `elem` locals style || not (careful style) ]
      <> careless (careful style)
      [ (2, (\c e fs -> "(" <> c <> " { " <> T.replace "E" e fs <> " })") <$> elements ["R", "Q", "A.R", "D", "Missing", "a"] <*> sub
              <*> elements ["x = E", "z = E", "x = E, x = 1", "x = E, y = 1"]) ]
  where
    sub       = expr style (n - 1)
    within vs = expr (binding vs style) (n - 1)
    operator  = frequency $ [(9, elements (["+", "<>", "<+>", "::", ".", "$", "`f`", "`D`", "=="] <> careless (careful style) [":+"]))] <> named style ["<+>"] <>
      careless (careful style) [(1, elements ["A.<+>", "`Z.f`"])]
    -- Far to the right, because it can be in a let that is.
    line      = "\n" <> T.replicate 300 " "
    doBlock   = do
      e       <- expr style 0
      (p, vs) <- pat style
      q       <- variable style
      let inner = binding (q : vs) style
      (\d f -> "(do" <> line <> p <> " <- " <> e <> line <> "let " <> q <> " = " <> d <> line <> f <> ")") <$> expr inner 0 <*> expr inner 0

-- * Kinds

-- | Declarations that refer to each other. Parameters are used as anything, also as different things.
genKinds :: Gen Text
genKinds = do
  n  <- choose (1, 5)
  ds <- for [1 .. n] $ \i -> do
    ps <- sublistOf ["a", "b", "r", "f"]
    let vars = if null ps then [] else ps
        t    = genKindType n vars (3 :: Int)
    marks <- for ps (\p -> frequency [(6, pure p), (if p == "r" then 2 else 0, pure ("{" <> p <> "}"))])
    frequency
      [ (3, (\ts -> T.unwords (["data T" <> show i] <> marks <> ["= C" <> show i] <> ts)) <$> (choose (0, 3) >>= \k -> vectorOf k t))
      , (2, (\u -> T.unwords (["type T" <> show i] <> marks <> ["=", u])) <$> t) ]
  k  <- choose (0, 3 :: Int)
  cls <- for [1 .. k] $ \i -> do
    supers <- sublistOf [ "K" <> show j | j <- [1 .. k], j /= i ]
    t      <- genKindType n ["a", "b", "f", "r"] 3
    ctx    <- elements ["", "Eq b => ", "Functor f => ", "K1 b => ", "K" <> show k <> " f => "]
    pure (T.unlines
      [ "class " <> (if null supers then "" else "(" <> T.intercalate ", " [ s <> " a" | s <- supers ] <> ") => ") <> "K" <> show i <> " a where"
      , "  m" <> show i <> " : " <> ctx <> "a' -> " <> t <> " -> a" ])
  sigs <- for [1 .. 2 :: Int] $ \i -> (\ctx t -> "s" <> show i <> " : " <> ctx <> t <> "\ns" <> show i <> " = s" <> show i)
    <$> elements ["", "Monad f => ", "(Eq a, Functor b) => "] <*> genKindType n ["a", "b", "f", "r"] 4
  pure (T.unlines (ds <> cls <> sigs))

genKindType :: Int -> [Text] -> Int -> Gen Text
genKindType types vars n
  | n <= 0    = frequency ((3, elements ["Int", "Bool", "Console"]) : [ (6, elements vars) | not (null vars) ])
  | otherwise = frequency $
      [ (2, genKindType types vars 0), (1, (\a b -> "(" <> a <> " -> " <> b <> ")") <$> sub <*> sub), (1, (\a -> "[" <> a <> "]") <$> sub)
      , (1, (\a b -> "(" <> a <> ", " <> b <> ")") <$> sub <*> sub)
      , (3, (\r a -> "(Eff " <> r <> " " <> a <> ")") <$> row <*> sub)
      , (2, (\c a -> "(" <> c <> " " <> a <> ")") <$> elements ["Maybe", "Result Int", "Handle", "Map Int"] <*> sub)
      , (5, (\i as -> "(" <> T.unwords (("T" <> show i) : as) <> ")") <$> choose (1, types) <*> (choose (0, 3) >>= \k -> vectorOf k (frequency [(3, sub), (1, row)]))) ]
      <> [ (4, (\v as -> "(" <> T.unwords (v : as) <> ")") <$> elements vars <*> (choose (1, 2) >>= \k -> vectorOf k sub)) | not (null vars) ]
  where
    sub = genKindType types vars (n - 1)
    row = frequency ([(1, pure "{Llm, Console}")] <> [ (3, elements vars) | not (null vars) ] <> [ (2, (\v -> "{Llm | " <> v <> "}") <$> elements vars) | not (null vars) ])

-- * Files

-- | The text of a program's own file, and other files by the names of modules. Files are looked for in d.
type Files' = (Text, [(Text, Text)])

-- | Files that import each other. Some are missing, and a few aren't what they should be.
genFiles :: Gen Files'
genFiles = do
  own    <- body "x"
  header <- elements ["", "", "module P (x) where\n"]
  there  <- (<>) <$> sublistOf modules <*> frequency [(4, pure []), (1, pure ["Map"])]
  others <- for there $ \n -> do
    called <- frequency [(20, pure n), (1, elements modules)]
    (n,) . (("module " <> called <> " (y) where\n") <>) <$> body "y"
  more   <- frequency [(4, pure ""), (1, ("module D (y) where\n" <>) <$> body "y")]
  pure (header <> own <> (if T.null more then "" else "\n" <> more), others)
  where
    modules = ["A", "B", "C", "D", "E"]
    body v = do
      k       <- choose (0, 3 :: Int)
      imports <- vectorOf k (frequency [(12, elements modules), (1, elements ["Map", "List"])])
      end     <- elements ["", "\n", "\n\n", "\n-- end"]
      pure (T.concat [ "import " <> n <> "\n" | n <- imports ] <> v <> " = 1" <> end)
