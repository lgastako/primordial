{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Loading modules and resolving names in the language itself (@compiler/Load.prim@ and
-- @compiler/Resolve.prim@), compared with the Haskell compiler: the same trees, and the same errors.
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
                        , sublistOf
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
import Primordial.Syntax.Scope     ( ScopeError(..) )

-- * Comparing

-- | What the language makes of each program: its modules and what is wrong with their names, or why it didn't
-- get to that.
resolved :: [Text] -> IO (Either Text [Text])
resolved programs = do
  sources <- for compilerModules $ \n -> (,) n <$> readFile (cs ("prelude/" <> n <> ".prim"))
  let source n = quoted (fromMaybe "" (L.lookup n sources))
  applied ["Lexer", "Syntax", "Parser", "Fixity", "Builtins", "Deps", "Resolve", "Load"]
    [ "import Fixity (FixityError(..))", "import Lexer (Place(..))", "import Load (Problem(..))", "import Resolve (ScopeError(..))"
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
    , "    Ok p -> (if null p.errors then \"right \" else \"wrong \") <> show (map (\\(m, _) -> m) p.modules)"
    , "      <> \"\\nerrors \" <> show (map (\\(ScopeError s2 message) -> (s2, message)) p.errors)"
    , "      <> \"\\nprovided \" <> show (length p.provided) <> (if s == everything then show (map (\\q -> definitions q.contents) p.provided) else \"\")"
    , "definitions (Module _ _ ds) = ds"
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
      Right r -> (if null (resolvedErrors r) then "right " else "wrong ") <> shown (map fst (toList (resolvedModules r)))
        <> "\nerrors " <> shown (map plain (resolvedErrors r))
        <> "\nprovided " <> show (length (resolvedProvided r))
        <> (if src == usingAll then shown (map providedDecls (toList (resolvedProvided r))) else "")
  where
    plain e = case e of
      ScopeError s message -> (s, message)
      Repeated s message _ -> (s, message)  -- only the scope check makes these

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
      Right r -> ordNub [ T.unpack (T.unwords (filter (T.all (/= '\'')) (T.words (T.take 60 m)))) | ScopeError _ m <- resolvedErrors r ]
      Left _  -> []

-- * Programs

-- | Whether a program should have no mistakes, as far as resolving names goes, and what modules it can use.
data Style = Style Bool [Text]

-- | Several small modules that import each other. They use the same few names for everything, so that in the
-- careless ones much is ambiguous, private, missing or in the wrong place.
genProgram :: Gen Text
genProgram = do
  careful <- frequency [(1, pure True), (2, pure False)]
  others  <- frequency $ (1, pure []) : (6, sublistOf ["A", "B", "C"]) :
    careless careful [(1, pure ["A", "B", "A"]), (1, elements [["Map"], ["B", "Prelude"], ["Main"]])]
  header  <- frequency $ (5, pure []) : (1, (: []) <$> genHeader careful "Main") : careless careful [(1, (: []) <$> genHeader careful "A")]
  body    <- genBody (Style careful others)
  rest    <- for (zip [1 ..] others) $ \(i, n) -> do
    h <- genHeader careful n
    -- Mostly only those after it, or nearly everything would be a circle.
    b <- frequency ((6, pure (drop i others)) : careless careful [(1, pure others)]) >>= genBody . Style careful
    pure (h : b)
  pure (T.unlines (header <> body <> concat rest))

-- | Choices that can be mistakes.
careless :: Bool -> [a] -> [a]
careless careful choices = if careful then [] else choices

genHeader :: Bool -> Text -> Gen Text
genHeader careful n = do
  -- A type can be listed twice, with its constructors and without.
  es <- frequency $ (3, elements [["f", "g", "h", "T(..)", "R(..)", "K(..)", "(<+>)"], ["T", "f", "g", "h", "R", "T(..)", "K(..)", "R(..)", "(<+>)"]]) :
    careless careful [(3, choose (0, 6) >>= \k -> vectorOf k genEntity)]
  pure ("module " <> n <> " (" <> T.intercalate ", " es <> ") where")

genEntity :: Gen Text
genEntity = frequency
  [ (8, elements ["f", "g", "h", "(<+>)", "T", "T(..)", "R(..)", "K(..)", "K", "S"])
  , (2, elements ["D", "D(..)", "m", "map", "Maybe(..)", "Maybe", "Eq", "(<>)", "S(..)", "f(..)", "(:+)", "Bool(..)", "ord", "primEq"]) ]

genBody :: Style -> Gen [Text]
genBody (Style careful others) = do
  k  <- choose (0, 3)
  -- With what each module is called here.
  (is, usable) <- if careful
    then unzip <$> for others (\n -> elements
      [ ("import " <> n, n), ("import " <> n, n), ("import " <> n <> " ()", n), ("import " <> n <> " as " <> n <> "2", n <> "2") ])
    else (\is' -> (is', [])) <$> vectorOf k genImport
  n  <- choose (1, 6)
  -- What headers list has to be there.
  let basic = ["f = 1", "g = 2", "h = 3", "a <+> b = f", "data T a = D | E a", "data R = R { x : Int, y : Int }", "class K a where", "  m : a -> Int"]
      style = Style careful usable
  ds <- vectorOf n (genDecl style)
  basic' <- if careful then pure basic else elements [basic, []]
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

-- | A name of one of the modules that can be used, if there is one.
named :: Style -> [Text] -> [(Int, Gen Text)]
named (Style _ others) names = [ (2, (\m n -> m <> "." <> n) <$> elements others <*> elements names) | not (null others) ]

genDecl :: Style -> Gen [Text]
genDecl style@(Style careful _) = frequency $
  [ (6, (\f ps e w -> [f <> " " <> T.unwords ps <> " = " <> e] <> w) <$> variable style <*> few (pat style) <*> expr style 3 <*> genWhere)
  , (1, (\f c e d -> [f, "  | " <> c <> " = " <> e, "  | otherwise = " <> d]) <$> variable style <*> expr style 1 <*> expr style 2 <*> expr style 1)
  , (1, (\e -> ["infixr 5 <+>", "a <+> b = " <> e]) <$> expr style 2)
  , (3, (\f t -> [f <> " : " <> t]) <$> variable style <*> signature)
  , (2, (\t u cls -> ["data T a = D " <> t <> " | E " <> u <> " | a :+ Int" <> cls]) <$> ty 0 <*> ty 0 <*> deriv)
  , (2, (\t cls -> ["data R = R { x : " <> t <> ", y : Int }" <> cls]) <$> ty 1 <*> deriv)
  , (1, pure ["data Q = Q { x : Int }"])
  , (1, (\t -> ["type S = " <> t]) <$> ty 2)
  , (1, (\c t e -> ["class " <> c <> " a => K a where", "  m : a -> " <> t, "  m _ = " <> e]) <$> className style <*> ty 1 <*> expr style 1)
  , (2, (\c t f e -> ["instance " <> c <> " " <> t <> " where", "  " <> f <> " = " <> e])
          <$> (if careful then pure "K" else className style)
          <*> elements (["(T a)", "R", "Int", "[a]", "(Maybe a)", "(a, b)"] <> careless careful ["A.R", "(S.T a)"]) <*> variable style <*> expr style 1)
  ]
  where
    ty        = type' style
    deriv     = elements (["", " deriving (Eq)", " deriving (Eq, K)"] <> careless careful [" deriving (A.K)"])
    signature = (<>) <$> frequency [(3, pure ""), (1, (<> " a => ") <$> className style)] <*> ty 2
    genWhere  = frequency
      [ (4, pure [])
      , (1, (\f e t -> ["  where", "    " <> f <> " = " <> e, "    g : " <> t, "    g = 1"]) <$> elements ["f", "h", "a"] <*> expr style 1 <*> ty 1) ]

className :: Style -> Gen Text
className style@(Style careful _) = frequency $
  [(5, elements ["Eq", "K", "K", "Prelude.Eq", "Ord"])] <> named style ["K"] <> careless careful [(1, elements ["A.K", "T"])]

few :: Gen a -> Gen [a]
few g = choose (0, 2) >>= \n -> vectorOf n g

variable :: Style -> Gen Text
variable (Style careful _) = elements (["f", "g", "h", "m", "x"] <> careless careful ["map"])

used :: Style -> Gen Text
used style@(Style careful _) = frequency $
  [(12, elements ["f", "g", "h", "a", "b", "x", "map", "not", "ord", "m"]), (1, elements ["Prelude.map", "Prelude.ord"])]
  <> named style ["f", "g", "m"] <> careless careful
    [(2, elements ["A.f", "B.g", "S.h", "Prelude.f", "Map.insert", "Z.f", "T.f", "primEq", "Prelude.primEq"])]

con :: Style -> Gen Text
con style@(Style careful _) = frequency $
  [(8, elements ["D", "E", "R", "Just", "True", "Nothing"]), (1, elements ["Prelude.Just", "Q", "Missing", "Prelude.True"])]
  <> named style ["D", "R"] <> careless careful [(2, elements ["A.D", "B.R", "S.D"])]

type' :: Style -> Int -> Gen Text
type' style@(Style careful _) n
  | n <= 0    = frequency $ [(6, elements ["Int", "a", "T", "R", "S", "K", "String", "Bool"]), (1, elements ["Prelude.Int", "Missing"])]
      <> named style ["T", "R"] <> careless careful [(1, elements ["A.T", "B.R", "Z.T"])]
  | otherwise = frequency
      [ (3, type' style 0)
      , (1, (\a b -> "(" <> a <> " -> " <> b <> ")") <$> sub <*> sub)
      , (1, (\a b -> "(" <> a <> " " <> b <> ")") <$> elements (["T", "Maybe", "f"] <> careless careful ["A.T"]) <*> sub)
      , (1, (\a -> "[" <> a <> "]") <$> sub)
      , (1, (\a b -> "(" <> a <> ", " <> b <> ")") <$> sub <*> sub)
      , (1, elements (["(Eff {Llm, Console | r} ())", "(Eff {T} a)"] <> careless careful ["(Eff {A.T | r} Int)"])) ]
  where
    sub = type' style (n - 1)

pat :: Style -> Gen Text
pat style@(Style careful _) = frequency $
  [ (5, elements ["a", "b", "x", "f", "_", "1"])
  , (2, (\c p -> "(" <> c <> " " <> p <> ")") <$> con style <*> elements ["a", "h", "_"])
  , (1, (\p q -> "(" <> p <> ", " <> q <> ")") <$> elements ["a", "m"] <*> con style)
  , (1, (\p -> "g@[" <> p <> "]") <$> con style)
  , (1, elements (["(a :: b)", "(a :+ b)"] <> careless careful ["(a A.:+ b)"]))
  , (2, (\fs -> "(R { " <> fs <> " })") <$> elements ["x = a", "x, y", "y = 1, x = h"]) ] <> careless careful
  [ (1, (\c fs -> "(" <> c <> " { " <> fs <> " })") <$> elements ["R", "Q", "A.R", "D"] <*> elements ["x = a", "z = 1", "x = 1, x = 2"]) ]

expr :: Style -> Int -> Gen Text
expr style@(Style careful _) n
  | n <= 0    = frequency [(5, used style), (2, con style), (1, elements ["1", "\"s\"", "'c'"])]
  | otherwise = frequency $
      [ (4, expr style 0)
      , (3, (\f x -> "(" <> f <> " " <> x <> ")") <$> sub <*> sub)
      , (3, (\l o r -> "(" <> l <> " " <> o <> " " <> r <> ")") <$> sub <*> operator <*> sub)
      , (1, (\e -> "(-" <> e <> ")") <$> sub)
      , (1, (\a b -> "(" <> a <> ", " <> b <> ")") <$> sub <*> sub)
      , (1, (\a b -> "[" <> a <> ", " <> b <> "]") <$> sub <*> sub)
      , (2, (\p e -> "(\\" <> p <> " -> " <> e <> ")") <$> pat style <*> sub)
      , (2, (\f a e -> "(let " <> f <> " " <> a <> " = " <> e <> " in " <> f <> " " <> e <> ")") <$> variable style <*> pat style <*> sub)
      , (1, (\c t e -> "(if " <> c <> " then " <> t <> " else " <> e <> ")") <$> sub <*> sub <*> sub)
      , (2, (\e p b -> "(case " <> e <> " of " <> p <> " -> " <> b <> ")") <$> sub <*> pat style <*> sub)
      , (1, doBlock)
      , (1, (\e t -> "(" <> e <> " : " <> t <> ")") <$> sub <*> type' style 1)
      , (2, (\e f -> "(" <> e <> ")" <> f) <$> sub <*> elements [".x", ".y", ".z", ".x.y"])
      , (2, (\e fs -> "(R { " <> T.replace "E" e fs <> " })") <$> sub <*> elements ["x = E, y = 1", "y = E, x = 2", "x, y"])
      , (2, (\v e fs -> "(" <> v <> " { " <> T.replace "E" e fs <> " })") <$> elements ["a", "x", "f"] <*> sub <*> elements ["x = E", "y = E, x = 2", "x"])
      ] <> careless careful
      [ (2, (\c e fs -> "(" <> c <> " { " <> T.replace "E" e fs <> " })") <$> elements ["R", "Q", "A.R", "D", "Missing", "a"] <*> sub
              <*> elements ["x = E", "z = E", "x = E, x = 1", "x = E, y = 1"]) ]
  where
    sub      = expr style (n - 1)
    operator = frequency $ [(9, elements ["+", "<>", "<+>", "::", ":+", ".", "$", "`f`", "`D`", "=="])] <> named style ["<+>"] <>
      careless careful [(1, elements ["A.<+>", "`Z.f`"])]
    doBlock  = (\p e q d f -> "(do\n     " <> p <> " <- " <> e <> "\n     let " <> q <> " = " <> d <> "\n     " <> f <> ")")
      <$> pat style <*> expr style 0 <*> variable style <*> expr style 0 <*> expr style 0

-- * Examples

spec_selfHostedResolve :: Spec
spec_selfHostedResolve = describe "name resolution in the language itself" $ do
  it "makes the same of all of our programs, and of what comes with the compiler" $ do
    paths    <- concat <$> for ["compiler", "examples", "prelude"] (\dir ->
      map (dir </>) . filter ((== ".prim") . takeExtension) <$> listDirectory dir)
    programs <- (usingAll :) <$> for paths joined
    found    <- resolved programs
    let wrong fs = [ difference f w | (f, w) <- zip fs (map expected programs), f /= w ]
    map (\fs -> (length fs, wrong fs)) found `shouldBe` Right (length programs, [])
    -- Those in prelude/ have the names of modules that come with the compiler.
    map (length . filter ("right " `T.isPrefixOf`)) found `shouldBe`
      Right (length programs - length compilerModules)

  it "says what is wrong with a library" $ do
    found <- applied ["Lexer", "Syntax", "Parser", "Fixity", "Builtins", "Deps", "Resolve", "Load"]
      [ "import Load", "import Resolve (ScopeError(..))", "import Syntax (Module)"
      , "base = Load.prepare \"module Prelude (f) where\\nf = 1\" [(\"L\", \"module L (g) where\\nimport K\\n\"), (\"M\", \"module M (\")]"
      , "outcome s = case base of"
      , "  Err _ -> \"no prelude\""
      , "  Ok b -> case Load.load b s of"
      , "    Err (Load.NotResolved n es) -> n <> \": \" <> intercalate \"; \" (map (\\(ScopeError _ message) -> message) es)"
      , "    Err (Load.NotParsed (Just n) _) -> n"
      , "    Err _ -> \"something else\""
      , "    Ok _ -> \"right\"" ]
      "outcome" ["main = f", "import L\nmain = f", "import M\nmain = f"]
    found `shouldBe` Right
      [ "right"
      , "L: this module doesn't define 'g', so it can't export it; there is no module 'K' (it would be in the file K.prim, next to the program)"
      , "M" ]

  it "copes with long programs in the stack of a browser" $ do
    let times n f = map f [1 .. n :: Int]
        long = T.unlines $
          [ "import A (" <> T.intercalate ", " (times 1000 (\i -> "g" <> show i)) <> ")", "main = [" <> T.intercalate ", " (times 3000 (\i -> "f" <> show (i `mod` 1000 + 1))) <> "]" ]
          <> times 1000 (\i -> "f" <> show i <> " x = x + g" <> show i)
          <> [ "steps = do" ] <> times 1000 (\i -> "  x" <> show i <> " <- f" <> show i) <> [ "  x1" ]
          <> [ "module A (" <> T.intercalate ", " (times 1000 (\i -> "g" <> show i)) <> ") where" ] <> times 1000 (\i -> "g" <> show i <> " = 1")
        -- Every line has another error.
        mistakes = T.unlines (times 2000 (\i -> "f" <> show i <> " = Prelude.g" <> show i))
    found <- resolved [long, mistakes]
    found `shouldBe` Right (map expected [long, mistakes])
    found `shouldSatisfy` either (const False) (\fs -> map (T.take 5) fs == ["right", "wrong"])
  where
    -- A file with the modules that it imports. It is taken as it is if it imports one of prelude/ from there.
    joined path = do
      src <- readFile path
      let locate :: Text -> IO (Maybe (FilePath, Text))
          locate n = do
            let file = takeDirectory path </> cs n <> ".prim"
            exists <- doesFileExist file
            if exists then Just . (,) file <$> readFile file else pure Nothing
      either (const src) snd <$> joinProgram locate path src
