{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Loading modules, resolving names and checking the scope in the language itself (@compiler/Load.prim@,
-- @compiler/Resolve.prim@ and @compiler/Scope.prim@), compared with the Haskell compiler: the same trees, and the
-- same errors.
module Primordial.SelfHosted.ResolveSpec
  ( prop_selfHostedResolve
  , spec_selfHostedResolve
  ) where

import Primordial.Prelude

import System.Directory ( doesFileExist
                        , listDirectory
                        )
import System.FilePath  ( takeDirectory
                        , takeExtension
                        , (</>)
                        )
import Test.Hspec       ( Spec
                        , describe
                        , it
                        , shouldBe
                        , shouldSatisfy
                        )
import Test.QuickCheck  ( Gen
                        , Property
                        , choose
                        , conjoin
                        , counterexample
                        , elements
                        , forAll
                        , frequency
                        , ioProperty
                        , property
                        , shuffle
                        , sublistOf
                        , suchThat
                        , tabulate
                        , vectorOf
                        , withMaxSuccess
                        )

import qualified Data.List as L
import qualified Data.Text as T

import Primordial.Compile          ( Access( Exported )
                                   , Provided(..)
                                   , Resolved(..)
                                   , resolveProgram
                                   )
import Primordial.Join             ( joinProgram )
import Primordial.SelfHosted.Run   ( applied
                                   , quoted
                                   )
import Primordial.SelfHosted.Shown ( difference
                                   , shown
                                   )
import Primordial.Syntax           ( parseFlatModules )
import Primordial.Syntax.AST       ( compilerModules
                                   , preludeModule
                                   )
import Primordial.Syntax.Scope     ( ScopeError(..)
                                   , scopeMessage
                                   )

-- * Comparing

frontEnd :: [Text]
frontEnd = ["Lexer", "Syntax", "Parser", "Fixity", "Builtins", "Errors", "Deps", "Resolve", "Scope", "Load"]

-- | What the language makes of each program: its modules and what is wrong with them, or why it didn't get to that.
resolved :: [Text] -> IO (Either Text [Text])
resolved programs = do
  sources <- for compilerModules $ \n -> (,) n <$> readFile (cs ("prelude/" <> n <> ".prim"))
  let source n = quoted (fromMaybe "" (L.lookup n sources))
  applied frontEnd
    [ "import Fixity (FixityError(..))", "import Lexer (Place(..))", "import Load (Problem(..))", "import Errors (ScopeError(..))"
    , "import Syntax (Span(..), Module(..))"
    , "base = Load.prepare " <> source preludeModule <> " ["
        <> T.intercalate ", " [ "(" <> quoted n <> ", " <> source n <> ")" | n <- compilerModules, n /= preludeModule ] <> "]"
    , "outcome : String -> String"
    , "outcome s = case base of"
    , "  Err problem -> show problem"
    , "  Ok b -> case Load.load b s of"
    , "    Err (NotParsed Nothing _) -> \"no parse\""
    , "    Err (NotArranged Nothing (FixityError (Span (Place l k) _) message)) -> \"t:\" <> showInt l <> \":\" <> showInt k <> \": error:\\n  \" <> message"
    , "    Err problem -> show problem"
    , "    Ok p -> (if null p.errors then \"right \" else \"wrong \") <> show p.modules"
    , "      <> \"\\nerrors \" <> show (map plain p.errors)"
    , "      <> \"\\nprovided \" <> show (length p.provided) <> (if s == everything then show (map (\\q -> definitions q.contents) p.provided) else \"\")"
    , "definitions (Module _ _ ds) = ds"
    , "plain e = case e of"
    , "  ScopeError s message -> (s, (message, Nothing))"
    , "  Repeated s message first -> (s, (message, Just first))"
    , "everything : String"
    , "everything = " <> quoted usingAll ]
    "outcome" programs

-- | A program that needs all that comes with the compiler, so that can be compared, too.
usingAll :: Text
usingAll = T.unlines ([ "import " <> n | n <- compilerModules ] <> [ "main = 1" ])

expected :: Text -> Text
expected src
  | Left _ <- parseFlatModules "t" src = "no parse"
  | otherwise = case resolveProgram Exported "t" src of
      Left e  -> T.strip e
      Right r -> (if null (resolvedErrors r) then "right " else "wrong ") <> shown (toList (resolvedModules r))
        <> "\nerrors " <> shown (map plain (resolvedErrors r))
        <> "\nprovided " <> show (length (resolvedProvided r))
        <> (if src == usingAll then shown (map providedDecls (toList (resolvedProvided r))) else "")
  where
    plain e = case e of
      ScopeError s message     -> (s, (message, Nothing))
      Repeated s message first' -> (s, (message, Just first'))

prop_selfHostedResolve :: Property
prop_selfHostedResolve = withMaxSuccess 1 . forAll (vectorOf 300 genProgram) $ \programs -> ioProperty $ do
  found <- resolved programs
  pure $ case found of
    Left e   -> counterexample (cs e) (property False)
    Right fs ->
      let wanted = map expected programs
      in tabulate "outcomes" (map kind wanted) . tabulate "errors" (concatMap messages programs) . conjoin $
        counterexample "wrong number of results" (length fs == length programs) :
        [ counterexample (cs (s <> "\n" <> difference f w)) (f == w) | (s, f, w) <- L.zip3 programs fs wanted ]
  where
    kind = T.unpack . T.takeWhile (`notElem` (" :" :: [Char]))
    -- Which rules were broken, without the names.
    messages src = case resolveProgram Exported "t" src of
      Right r -> ordNub [ T.unpack (T.unwords (filter (T.all (/= '\'')) (T.words (T.take 60 (fst (T.breakOn " (first at" (scopeMessage "t" e))))))) | e <- resolvedErrors r ]
      Left _  -> []

-- * Programs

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
genProgram :: Gen Text
genProgram = do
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
  pure (is <> basic' <> onlyOne "type S " (concat ds))
  where
    genImport = do
      m     <- frequency ([ (4, pure n) | n <- others ] <> [(2, pure "Prelude"), (1, elements ["Map", "Set", "Handlers", "A", "Missing"])])
      alias <- frequency [(4, pure ""), (1, (" as " <>) <$> elements ["S", "A", "Prelude"])]
      es    <- choose (0, 4) >>= \k -> vectorOf k genEntity
      items <- frequency
        [ (3, pure ""), (if m == "Prelude" then 1 else 4, pure (" (" <> T.intercalate ", " es <> ")"))
        , (if m == "Prelude" then 6 else 1, pure (" hiding (" <> T.intercalate ", " es <> ")")) ]
      pure ("import " <> m <> alias <> items)
    -- Which of several synonyms with the same name counts when looking for circles is up to chance in the Haskell
    -- compiler, so there is only one that can be in a circle.
    onlyOne start ls = case break (start `T.isPrefixOf`) ls of
      (before, l : after) -> before <> (l : filter (not . (start `T.isPrefixOf`)) after)
      _                   -> ls

-- | Declarations that are wrong, whatever else there is. None is there twice, because of the circles of
-- synonyms (see 'genBody').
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

-- * Examples

spec_selfHostedResolve :: Spec
spec_selfHostedResolve = describe "name resolution and scope check in the language itself" $ do
  it "makes the same of all of our programs, and of what comes with the compiler" $ do
    paths    <- concat <$> for ["compiler", "examples", "prelude"] (\dir ->
      map (dir </>) . filter ((== ".prim") . takeExtension) <$> listDirectory dir)
    programs <- (usingAll :) <$> for paths joined
    found    <- resolved programs
    map (disagreements programs) found `shouldBe` Right []
    -- Those in prelude/ have the names of modules that come with the compiler.
    map (length . filter ("right " `T.isPrefixOf`)) found `shouldBe`
      Right (length programs - length compilerModules)

  it "makes the same of the examples for the Haskell compiler" $ do
    -- The first argument of messagesOf, wherever that is a literal.
    spec <- readFile "test/Primordial/Syntax/ScopeSpec.hs"
    let examples = [ T.pack src | part <- drop 1 (T.splitOn "messagesOf " spec), [(src, _)] <- [reads (T.unpack part)] ]
        -- Of two synonyms with the same name, the first counts.
        programs = "type A = [A]\ntype A = Int\n" : "type A = Int\ntype A = [A]\n" : filter (not . beyondLexer) examples
    length programs `shouldSatisfy` (> 50)
    found <- resolved programs
    map (disagreements programs) found `shouldBe` Right []

  it "says what is wrong with a library" $ do
    found <- applied frontEnd
      [ "import Load", "import Errors (ScopeError(..))", "import Syntax (Module)"
      , "base = Load.prepare \"module Prelude (f) where\\nf = 1\" [(\"L\", \"module L (g) where\\nimport K\\n\"), (\"M\", \"module M (\"), (\"N\", \"module N (h) where\\nh = nope\\nf = 1\\nh = 2\")]"
      , "outcome s = case base of"
      , "  Err _ -> \"no prelude\""
      , "  Ok b -> case Load.load b s of"
      , "    Err (Load.NotRight n es) -> n <> \": \" <> intercalate \"; \" (map message es)"
      , "    Err (Load.NotParsed (Just n) _) -> n"
      , "    Err _ -> \"something else\""
      , "    Ok _ -> \"right\""
      , "message e = case e of"
      , "  ScopeError _ m -> m"
      , "  Repeated _ m _ -> m" ]
      "outcome" ["main = f", "import L\nmain = f", "import M\nmain = f", "import N\nmain = f"]
    found `shouldBe` Right
      [ "right"
      , "L: this module doesn't define 'g', so it can't export it; there is no module 'K' (it would be in the file K.prim, next to the program)"
      , "M"
      , "N: variable not in scope: 'nope'; multiple definitions of 'h'" ]

  it "copes with long programs in the stack of a browser" $ do
    let times n f = map f [1 .. n :: Int]
        long = T.unlines $
          [ "import A (" <> T.intercalate ", " (times 1000 (\i -> "g" <> show i)) <> ")", "main = [" <> T.intercalate ", " (times 3000 (\i -> "f" <> show (i `mod` 1000 + 1))) <> "]" ]
          <> times 1000 (\i -> "f" <> show i <> " x = x + g" <> show i)
          <> [ "steps = do" ] <> times 1000 (\i -> "  x" <> show i <> " <- f" <> show i) <> [ "  x1" ]
          <> [ "module A (" <> T.intercalate ", " (times 1000 (\i -> "g" <> show i)) <> ") where" ] <> times 1000 (\i -> "g" <> show i <> " = 1")
        -- Every line has another error.
        mistakes = T.unlines (times 2000 (\i -> "f" <> show i <> " = Prelude.g" <> show i))
        repeated = T.unlines $
          times 1000 (\i -> "g" <> show i <> " : Int") <> times 1000 (const "f = 1\ng = 2") <> times 1000 (\i -> "type T" <> show i <> " = T" <> show (i + 1))
          <> [ "type T1001 = T1", "h " <> T.unwords (times 1000 (const "a")) <> " = [" <> T.intercalate ", " (times 2000 (\i -> "x" <> show i)) <> "]" ]
          <> [ "k = do" ] <> times 1000 (\i -> "  let y = " <> show i) <> times 1000 (const "  y <- pure 1") <> [ "  z" ]
          <> times 1000 (\i -> "l " <> show i <> " = " <> show i) <> [ "l = 1" ]
          <> [ "data D = " <> T.intercalate " | " (times 1000 (const "C")), "class C a where" ] <> times 1000 (const "  m : a")
        programs = [long, mistakes, repeated]
    found <- resolved programs
    map (disagreements programs) found `shouldBe` Right []
    map (map (T.take 5)) found `shouldBe` Right ["right", "wrong", "wrong"]
  where
    disagreements programs fs =
      [ "wrong number of results" | length fs /= length programs ] <>
      [ s <> "\n" <> difference f w | (s, f, w) <- L.zip3 programs fs (map expected programs), f /= w ]
    -- Numbers that don't even fit in an Int with a minus sign end the lexer, so nothing else is reported.
    beyondLexer src = any (`T.isInfixOf` src) ["99999999999999999999", "9223372036854775809"]
    -- A file with the modules that it imports. It is taken as it is if it imports one of prelude/ from there.
    joined path = do
      src <- readFile path
      let locate :: Text -> IO (Maybe (FilePath, Text))
          locate n = do
            let file = takeDirectory path </> cs n <> ".prim"
            exists <- doesFileExist file
            if exists then Just . (,) file <$> readFile file else pure Nothing
      either (const src) snd <$> joinProgram locate path src
