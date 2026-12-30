{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Code generation in the language itself (@compiler/Desugar.prim@ and what comes after it), compared with the Haskell compiler.
module Primordial.SelfHosted.CodegenSpec
  ( prop_selfHostedCode
  , spec_selfHostedCode
  , spec_selfHostedCodeAcross
  , spec_selfHostedCodeClasses
  , spec_selfHostedCodeCodegen
  , spec_selfHostedCodeEff
  , spec_selfHostedCodeLaziness
  , spec_selfHostedCodeAlone
  , spec_selfHostedCodeLong
  , spec_selfHostedCodeOurs
  ) where

import Primordial.Prelude

import Test.Hspec      ( Spec
                       , describe
                       , it
                       , shouldBe
                       , shouldSatisfy
                       )
import Test.QuickCheck ( Property
                       , forAll
                       , vectorOf
                       , withMaxSuccess
                       )

import qualified Data.ByteString.Base64 as B64
import qualified Data.List       as L
import qualified Data.Map.Strict as Map
import qualified Data.Text       as T

import Primordial.Codegen.Core        ( Core(..) )
import Primordial.Codegen.Desugar     ( Program( Program ) )
import Primordial.Codegen.Strictness  ( signatures )
import Primordial.Codegen.Wasm        ( lowerProgram )
import Primordial.Compile             ( Checked(..)
                                      , checkProgram
                                      , desugared
                                      )
import Primordial.SelfHosted.Compared ( agree
                                      , agreeing
                                      , codeGenerator
                                      , inParts
                                      , judged
                                      , resolvedAlone
                                      )
import Primordial.SelfHosted.Run      ( applied
                                      , examplesIn
                                      , ourRoots
                                      , preparedBase
                                      , usingAll
                                      )
import Primordial.SelfHosted.Shown    ( shown
                                      , shownArg
                                      )
import Primordial.SelfHosted.Typed    ( acrossModules
                                      , classBasis
                                      , cornerPrograms
                                      , genTyped
                                      )
import Primordial.Syntax.AST          ( Module
                                      , compilerModules
                                      , preludeModule
                                      )
import Primordial.Typecheck           ( typeCheckModule )

-- | What is made of whole programs: their Core, the signatures of all functions, and the module. The Core of what comes with the compiler is
-- left out, unless the program begins with @-- all@.
whole :: [Text] -> IO (Either Text [Text])
whole programs = do
  base <- preparedBase
  flip inParts programs $ applied codeGenerator
    [ "import Check (Checked(..))", "import Load", "import Desugar", "import Strictness", "import Generate", "import Bytes", "import Syntax (compilerModules)"
    , "base = " <> T.replace "Load.prepare" "Check.prepare" base
    , "outcome : String -> String"
    , "outcome s = case base of"
    , "  Err _ -> \"no base\""
    , "  Ok b -> case Check.check b Nothing s of"
    , "    Err _ -> \"no program\""
    , "    Ok c -> case Desugar.desugar c.elaborated of"
    , "      Err e -> \"wrong \" <> e"
    , "      Ok ds -> \"right \" <> show (filter (\\(n, _) -> take 6 (unpack s) == unpack \"-- all\" || isOwn n) ds) <> show (Strictness.signatures ds)"
    , "        <> moduleOf (map (\\n -> (n, c.program <> \".\" <> n)) [\"main\", \"resume\"]) ds"
    , "moduleOf names ds = case Generate.generate names ds of"
    , "  Err e -> e"
    , "  Ok b -> Bytes.toBase64 b"
    , "isOwn n = case splitOn '.' (unpack n) of"
    , "  m :: _ -> not (elem (pack m) compilerModules)"
    , "  [] -> True" ]
    "outcome"

expectedWhole :: Text -> Text
expectedWhole source = case checkProgram "t" source of
  Left _  -> "no program"
  Right c -> made (\n -> "-- all" `T.isPrefixOf` source || T.takeWhile (/= '.') n `notElem` compilerModules) (checkedMain c) (checkedModule c)

made :: (Text -> Bool) -> Text -> Module -> Text
made which name m = case desugared m of
  Left e             -> "wrong " <> e
  Right (Program ds) -> "right " <> shown (filter (which . fst) ds) <> demanded ds <> wasm name ds

-- | The module, given the name of the one that main counts of.
wasm :: Text -> [(Text, Core)] -> Text
wasm name ds = either identity (cs . B64.encode) (lowerProgram [ (n, name <> "." <> n) | n <- ["main", "resume"] ] (Program ds))

-- | Which parameters all functions with names demand.
demanded :: [(Text, Core)] -> Text
demanded ds = T.unwords
  [ "Signatures"
  , shownArg (Map.fromList [ (n, bs) | (Left n, bs) <- sigs ])
  , shownArg (Map.fromList [ (v, bs) | (Right v, bs) <- sigs ]) ]
  where
    sigs = Map.toList (signatures ds)

-- | The same for modules that can only use what is built in, or that are a prelude themselves. Matches don't have to be exhaustive
-- here, because most of the generated ones aren't.
alone :: [Text] -> IO (Either Text [Text])
alone = aloneWith "(\\ds -> show ds <> show (Strictness.signatures ds) <> moduleOf ds)" []

-- | Given what to do with the definitions, and what is needed for that.
aloneWith :: Text -> [Text] -> [Text] -> IO (Either Text [Text])
aloneWith use more = inParts $ applied codeGenerator (
  [ "import Core", "import Strictness", "import Generate", "import Bytes", "import Fixity", "import Parser", "import Resolve", "import Scope", "import Typecheck", "import Desugar"
  , "outcome : String -> String"
  , "outcome s = case Parser.parseModules s of"
  , "  Ok [m] -> case Fixity.resolveFixities scope.fixities m of"
  , "    Ok fixed -> case Resolve.resolveNames scope fixed of"
  , "      (_, m2) -> case Typecheck.typeCheckModule m2 of"
  , "        Ok (_, m3) -> (case Desugar.desugar m3 of"
  , "          Err e -> \"wrong \" <> e"
  , "          Ok ds -> \"right \" <> " <> use <> " ds)"
  , "        Err _ -> \"no program\""
  , "    Err _ -> \"no program\""
  , "  _ -> \"no program\""
  , "scope : Resolve.InScope"
  , "scope = Resolve.openly Resolve.builtinExports"
  , "moduleOf ds = case Generate.generate [(\"main\", \"Prelude.main\"), (\"resume\", \"Prelude.resume\")] ds of"
  , "  Err e -> e"
  , "  Ok b -> Bytes.toBase64 b" ] <> more)
  "outcome"

expectedAlone :: Text -> Text
expectedAlone source = case first (const ()) (resolvedAlone source) >>= first (const ()) . typeCheckModule of
  Right (_, m) -> made (const True) "Prelude" m
  Left _       -> "no program"

-- | Generated programs have a small prelude of their own in them. These are the built-in functions that it doesn't define.
completed :: Text -> Text
completed p
  | "module Prelude" `T.isPrefixOf` p = p <> "xs ++ ys = case xs of\n  [] -> ys\n  x :: rest -> x :: (rest ++ ys)\nf . g = \\x -> f (g x)\n"
  | otherwise                         = p

-- | The same, with the whole prelude.
wholeCorners :: [Text]
wholeCorners = map T.unlines
  [ [ "import Prelude hiding ((&&), (||), otherwise)", "a && b = [a, b]", "a || b = (b, a)", "otherwise = 1", "f x = (x && x, x || x, otherwise)" ]
  , [ "f x = (shiftL x 1, shiftR x 2, bitAnd x 3, bitOr x 4, div x 5, mod x 6, negate x, -x, x - 7)", "g x y = (x && y, x || y, (&&) x, (||), not x)", "h x | x == 1 = 1", "    | otherwise = 2" ] ]

-- | Programs with what the Haskell compiler makes of them, without those that aren't any.
those :: (Text -> Text) -> [Text] -> [(Text, Text)]
those expected = filter ((/= "no program") . snd) . judged expected

prop_selfHostedCode :: Property
prop_selfHostedCode = withMaxSuccess 1 . forAll (vectorOf 300 (completed <$> genTyped True)) $ \programs ->
  let (ps, ws) = unzip (those expectedAlone programs) in agreeing (alone ps) ps ws

spec_selfHostedCodeOurs :: Spec
spec_selfHostedCodeOurs = describe "code generation in the language itself" $
  it "makes the same of all the programs that we have" $ do
    programs <- judged expectedWhole . (("-- all\n" <> usingAll) :) <$> ourRoots
    length programs `shouldSatisfy` (> 5)
    filter (/= "right") (map (T.take 5 . snd) programs) `shouldBe` []
    agree whole programs

spec_selfHostedCodeAlone :: Spec
spec_selfHostedCodeAlone = describe "code generation in the language itself" $
  it "makes the same of modules without a prelude" $ do
    let programs = those expectedAlone (map completed (cornerPrograms <> corners))
    length programs `shouldSatisfy` (> 50)
    [ T.unlines (T.lines p L.\\ T.lines classBasis) | p <- map completed corners, p `notElem` map fst programs ] `shouldBe` []
    agree alone programs

spec_selfHostedCodeLong :: Spec
spec_selfHostedCodeLong = describe "code generation in the language itself" $
  it "copes with long and deeply nested programs in the stack of a browser" $ do
    -- Printing it would need a deep stack, so this only counts what is in it.
    found <- aloneWith "(\\ds -> size ds <> show (Strictness.signatures ds) <> moduleOf ds)"
      [ "size : [(String, Core.Core)] -> String", "size ds = showInt (count 0 (map (\\(_, c) -> c) ds))"
      , "count : Int -> [Core.Core] -> Int", "count n [] = n", "count n (c :: rest) = count (n + 1) (foldl (\\below x -> x :: below) rest (inside c))"
      , "inside c = case c of"
      , "  Core.CApp f as -> f :: as", "  Core.CLam _ b -> [b]", "  Core.CLet _ r b -> [r, b]", "  Core.CLetRec bs b -> b :: map (\\(_, r) -> r) bs"
      , "  Core.CCon _ as -> as", "  Core.CPrim _ as -> as", "  Core.CIf a b d -> [a, b, d]", "  Core.CMatch _ _ b -> [b]"
      , "  Core.CGuard a b -> [a, b]", "  Core.CAlt a b -> [a, b]", "  _ -> []" ] longPrograms
    found `shouldBe` Right (map size longPrograms)
  where
    size :: Text -> Text
    size p = case first (const ()) (resolvedAlone p) >>= first (const ()) . typeCheckModule of
      Right (_, m) | Right (Program ds) <- desugared m -> "right " <> show (sum (map (count . snd) ds)) <> demanded ds <> wasm "Prelude" ds
      _ -> "no program"
    count :: Core -> Int
    count c = 1 + sum (map count (case c of
      CApp f as    -> f : as
      CLam _ b     -> [b]
      CLet _ r b   -> [r, b]
      CLetRec bs b -> b : map snd bs
      CCon _ as    -> as
      CPrim _ as   -> as
      CIf a b d    -> [a, b, d]
      CMatch _ _ b -> [b]
      CGuard a b   -> [a, b]
      CAlt a b     -> [a, b]
      _            -> []))

-- | Programs for what the others hardly ever have in them.
corners :: [Text]
corners = map ((classBasis <>) . T.unlines)
  [ -- What a match that fails goes on with
    [ "f x", "  | x == y = 1", "  where y = 2", "f _ = 3", "g x", "  | h x = 1", "  where h n = if n == 0 then True else h (n - 1)", "g _ = 3" ]
  , [ "f ((a, b), 1) = a", "f _ = 0", "g x = case x of", "  y@(Some 1) -> y", "  z -> None", "h (Pair (Pair a 's') _) = a", "h (Pair (Pair a _) b) = b" ]
  , [ "f | 1 == 2 = 3", "g = let a | 1 == 2 = 3 in a", "h x = case x of", "  1 | x == 2 -> 3", "    | x == 3 -> 4", "  _ | otherwise -> 5" ]
    -- Too few arguments, and too many
  , [ "f x = [seq 1, seq \"s\", seq x, seq f, seq (f x), seq None]", "g = (Pair (f 1), Pair 1, Pair, Node Leaf, primStrSlice \"abc\" 1, primStrSlice (show 1))", "h x = seq x same x" ]
  , [ "f x = (seq x same) x", "g a b = seq a (seq b) same 1", "h = map ord (Some 'c')", "k = (chr 1, ord 'c', chr, negate, (+), primEq 1)" ]
    -- What definitions refer to, and what only has the same name
  , [ "f = let", "    a = b", "    b = c where c = let a = 1 in a", "  in a" ], [ "f = let", "    a = b", "    b = a where a = 1", "  in a" ]
  , [ "f = let", "    a = b", "    b = let a = 1 in a", "  in a" ], [ "f = let", "    a = b 1", "    b a = a", "  in a" ], [ "f = let", "    a = b 1", "    b = \\a -> a", "  in a" ]
  , [ "f = let", "    a = b 1", "    b x = case x of", "      a -> a", "  in a" ], [ "f = let", "    a = -b", "    b = 3", "  in a" ]
  , [ "f = let", "    a = (b 1, b 'c')", "    b x = do", "      a <- Some x", "      Some a", "  in a" ], [ "f = let", "    a = (b 1, b 'c')", "    b x = do", "      let a = x", "      Some a", "  in a" ]
  , [ "f = let", "    a = (Pair 1 'c') { one = b 1, two = b 'c' }", "    b x = x", "  in a" ]
  , [ "f = let", "    d = [c, b, a, e]", "    a = 1", "    e = b", "    b = 2", "    c = a", "  in d" ], [ "f = let", "    a x = b x + c x + d x", "    b x = 1", "    d x = a x", "    c x = e x", "    e x = d x", "  in a" ]
  , [ "f = let", "    b = (Pair 1 'c') { one = a 1, two = a 'c' }", "    a x = x", "  in b" ], [ "f = let", "    a = (b 1 's') { one = 2 }", "    b x y = Pair x y", "  in (a, b 's' 1)" ], [ "f = let", "    b = (a 1 's') { one = 2 }", "    a x y = Pair x y", "  in (b, a 's' 1)" ]
  , [ "f = let", "    b = -a", "    a = 3", "  in b" ], [ "f = let", "    a | b = 1", "      | otherwise = 2", "    b = True", "  in a" ], [ "f = let", "    b | a = 1", "      | otherwise = 2", "    a = True", "  in b" ]
    -- What is certain to be evaluated, whichever way it goes
  , [ "f x y z", "  | x == 1 = y + z", "  | True = z", "g x y | x == 1 = y", "g x y = y + 1", "h a@(b@c) d = b + 1", "k x y = (case x of", "  1 -> 2) + y" ]
  , [ "f x = let y = div x 2 in if x == 1 then y else y + 1", "g x = let y = div x 2 in case x of", "  1 -> y", "  _ -> y + 1", "h x = let y = div x 2 in case x of", "  1 -> y" ]
  , [ "f x = let y = div x 2 in case x of", "  1 | x == 2 -> y", "  _ -> y + 1", "g x = case div x 2 of", "  n | x == 1 -> n", "  m -> m + 1", "h x = let y = div x 2 in case x of", "  1 | x == 2 -> y", "  _ -> 1" ]
    -- What is known to be evaluated afterwards
  , [ "f c x = (if c then x + 1 else 2) + x", "g c x = (if c then 2 else x + 1) + x", "h c x = (case c of", "  1 -> x", "  _ -> 1) + x", "k c x = (case c of", "  1 -> 1", "  _ -> x) + x", "l x y = seq x (x + y)", "m x = seq (x + 1) x" ]
  , [ "f x = let y = x in Some (x + y)", "g x@y = Some (x * y, x)", "h = let i = f1 in Some (i, i 1)", "f1 x = x", "k x \"a\" = 1", "k x s = primStrLen s", "l x s = case x of", "  Pair 1 \"b\" -> s", "  Pair n t -> t" ]
  , [ "f x = let y = div x 2 in case x of", "  n | n == 2 -> y", "  _ -> 1", "g x = let y = div x 2 in case x of", "  n | n == 2 -> y", "  _ -> y + 1" ]
  , [ "resume = main", "main x = x" ], [ "resume x = x" ], [ "main = 1" ]
  ]

-- | Programs in which much follows something else, or is inside of it.
longPrograms :: [Text]
longPrograms =
  [ classBasis <> T.unlines ([ "a = do" ] <> statements "  " <> [ "b n = c 1", "  where", "    c k = do" ] <> statements "      ")
  , classBasis <> T.unlines ([ "a = [" <> T.intercalate ", " (times (\i -> show i)) <> "]" ]
      <> [ "b x" ] <> times (\i -> "  | x == " <> show i <> " = 'c'") <> [ "  | otherwise = 'd'" ]
      <> times (\i -> "c " <> show i <> " = " <> show i) <> [ "c _ = 0" ]
      <> [ "d x = case x of" ] <> times (\i -> "  " <> show i <> " -> " <> show i) <> [ "  _ -> 0" ]
      <> [ "e = let" ] <> times (\i -> "    a" <> show i <> " = " <> (if i == 1 then "1" else "a" <> show (i - 1))) <> [ "  in a1000" ]
      <> [ "f = let" ] <> times (\i -> "    a" <> show i <> " = a" <> show (i `mod` 1000 + 1)) <> [ "  in a1000" ]
      <> times (\i -> "g" <> show i <> " x = " <> (if i == 1 then "x" else "g" <> show (i - 1) <> " (x + 1)")) ) ]
  where
    times :: (Int -> Text) -> [Text]
    times f = map f [1 .. 1000]
    statements :: Text -> [Text]
    statements s = times (\i -> s <> (if even i then "say " <> show i else "x" <> show i <> " <- query \"\"")) <> [ s <> "pure x999" ]

spec_selfHostedCode :: Spec
spec_selfHostedCode = describe "code generation in the language itself" $
  it "makes the same of programs for each of its parts" $ do
    let programs = those expectedWhole wholeCorners
    [ p | p <- wholeCorners, p `notElem` map fst programs ] `shouldBe` []
    agree whole programs

spec_selfHostedCodeAcross :: Spec
spec_selfHostedCodeAcross = describe "code generation in the language itself" $
  it "makes the same of all combinations of libraries, and of programs that use much of them" $ do
    let libraries = filter (/= preludeModule) compilerModules
        programs  = those expectedWhole ([ T.unlines ([ "import " <> n | n <- ns ] <> ["main = 1"]) | ns <- reverse (subsequences libraries) ] <> fst acrossModules)
    length programs `shouldBe` 2 ^ length libraries + length (fst acrossModules)
    agree whole programs

-- The programs in our specs. These are separate, so that they can run at the same time.

spec_selfHostedCodeCodegen, spec_selfHostedCodeLaziness, spec_selfHostedCodeClasses, spec_selfHostedCodeEff :: Spec
spec_selfHostedCodeCodegen  = fromSpecs 40 ["Codegen", "Modules"]
spec_selfHostedCodeLaziness = fromSpecs 20 ["Laziness", "Records"]
spec_selfHostedCodeClasses  = fromSpecs 20 ["Classes", "Handler"]
spec_selfHostedCodeEff      = fromSpecs 20 ["Eff", "Fork", "Swap"]

fromSpecs :: Int -> [Text] -> Spec
fromSpecs atLeast names = describe "code generation in the language itself" $
  it ("makes the same of the programs in the specs " <> cs (T.unwords names)) $ do
    programs <- those expectedWhole . concat <$> traverse examplesIn [ "test/Primordial/" <> cs n <> "Spec.hs" | n <- names ]
    length programs `shouldSatisfy` (> atLeast)
    agree whole programs
