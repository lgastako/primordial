{-# OPTIONS_GHC -freduction-depth=400 #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.Syntax.ParserSpec
  ( prop_roundTrip
  , prop_roundTripModules
  , spec_parser
  ) where

import Primordial.Prelude

import Test.Hspec      ( Spec
                       , describe
                       , expectationFailure
                       , it
                       , shouldBe
                       , shouldSatisfy
                       )
import Test.QuickCheck ( Property
                       , counterexample
                       , forAll
                       , (===)
                       )

import System.Timeout  ( timeout )

import qualified Data.Text as T

import Primordial.Syntax         ( fixProgram
                                 , parseFlatModules
                                 , parseProgram
                                 , renderSyntaxError
                                 )
import Primordial.Syntax.AST
import Primordial.Syntax.Fixity  ( defaultFixities )
import Primordial.Syntax.Gen     ( genModule
                                 , genModules
                                 )
import Primordial.Syntax.Helpers ( exprAs
                                 , moduleAs
                                 , patAs
                                 , programOf
                                 )
import Primordial.Syntax.Pretty  ( renderModule
                                 , renderModules
                                 )

-- | Printing any (resolved) syntax tree and parsing the result gives back
-- the same tree.
prop_roundTrip :: Property
prop_roundTrip = forAll genModule $ \m ->
  let src = renderModule m
  in counterexample (cs ("--- rendered source ---\n" <> src)) $
       case parseProgram "<generated>" src of
         Left err -> counterexample (cs (renderSyntaxError "<generated>" err)) False
         Right m' -> stripSpans m' === m

prop_roundTripModules :: Property
prop_roundTripModules = forAll genModules $ \ms ->
  let src = renderModules ms
  in counterexample (cs ("--- rendered source ---\n" <> src)) $
       case parseFlatModules "<generated>" src >>= traverse (fixProgram defaultFixities) of
         Left err  -> counterexample (cs (renderSyntaxError "<generated>" err)) False
         Right ms' -> map stripSpans ms' === ms

-- | The declarations of a module, without spans.
declsOf :: Text -> Either Text [Decl]
declsOf = map (moduleDecls . stripSpans) . programOf

-- | The modules of a text, rendered back.
modulesAs :: Text -> Either Text Text
modulesAs = bimap (renderSyntaxError "<test>") renderModules . parseFlatModules "<test>"

failsWith :: Text -> Either Text a -> Bool
failsWith why = either (T.isInfixOf why) (const False)

isLeft' :: Either a b -> Bool
isLeft' = either (const True) (const False)

n :: Text -> Name
n = Name

spec_parser :: Spec
spec_parser = do
  describe "declarations" $ do
    it "parses data declarations" $
      declsOf "data Maybe a = Nothing | Just a\ndata Void\n" `shouldBe` Right
        [ DData noSpan (n "Maybe") [AnyParam (n "a")]
            [ ConDecl noSpan (n "Nothing") [] []
            , ConDecl noSpan (n "Just") [] [TVar noSpan (n "a")]
            ] []
        , DData noSpan (n "Void") [] [] []
        ]
    it "parses type synonyms" $
      moduleAs "type Pair a b = (a, b)" `shouldBe` Right "type Pair a b = (a, b)\n"
    it "parses records" $ do
      moduleAs "data P = P\n  { x, y : Int\n  , f : a -> b\n  }\n" `shouldBe`
        Right "data P = P { x : Int, y : Int, f : a -> b }\n"
      moduleAs "a = P { x = 1, y }\nb = p { x = 2 }.x\nc = f m.at.x p { x = 1 }\n" `shouldBe`
        Right "a = P { x = 1, y = y }\n\nb = p { x = 2 }.x\n\nc = f m.at.x p { x = 1 }\n"
      moduleAs "f P { x } (Just Q { y = [z] }) = 1\n" `shouldBe` Right "f P { x = x } (Just Q { y = [z] }) = 1\n"
      moduleAs "a = P {}\n" `shouldSatisfy` isLeft
      moduleAs "a = S.p.x\nb = S.P { x = 1 }\n" `shouldBe` Right "a = S.p.x\n\nb = S.P { x = 1 }\n"
    it "takes a dot for a field only without spaces" $
      moduleAs "a = f . g\nb = f. g\nc = f .g\nd = f.g\n" `shouldBe`
        Right "a = (f . g)\n\nb = (f . g)\n\nc = (f . g)\n\nd = f.g\n"
    it "parses parameters that are rows of effects" $ do
      moduleAs "data Eff {r} a = Done a\ntype T { r } = Int" `shouldBe`
        Right "data Eff {r} a = Done a\n\ntype T {r} = Int\n"
      moduleAs "data Eff {A} a\n" `shouldSatisfy` isLeft
    it "parses signatures for several names, including operators" $
      declsOf "f, (+++) : Int" `shouldBe` Right
        [ DSig noSpan [n "f", n "+++"] (TCon noSpan (n "Int")) ]
    it "parses function types right-associatively" $
      moduleAs "f : (a -> b) -> [a] -> Maybe b" `shouldBe`
        Right "f : (a -> b) -> [a] -> Maybe b\n"
    it "groups adjacent equations into one function" $
      map (map clauseCount) (declsOf "f 0 = 1\nf n = n\ng = 2\nf x = x\n")
        `shouldBe` Right [Just (n "f", 2), Just (n "g", 1), Just (n "f", 1)]
    it "parses infix definitions of operators" $
      moduleAs "Cons x xs +++ ys = Cons x (xs +++ ys)\nx `plus` y = x + y\n" `shouldBe`
        Right "Cons x xs +++ ys = Cons x (xs +++ ys)\n\nplus x y = (x + y)\n"
    it "parses guards and where clauses" $
      moduleAs "abs n\n  | n < 0 = negate n\n  | otherwise = n\n  where\n    unused = 1\n" `shouldBe`
        Right "abs n\n  | (n < 0) = negate n\n  | otherwise = n\n  where\n    unused = 1\n"
    it "parses infix constructor declarations" $
      declsOf "data L a = Nil | a :+ L a" `shouldBe` Right
        [ DData noSpan (n "L") [AnyParam (n "a")]
            [ ConDecl noSpan (n "Nil") [] []
            , ConDecl noSpan (n ":+") []
                [ TVar noSpan (n "a")
                , TApp noSpan (TCon noSpan (n "L")) (TVar noSpan (n "a"))
                ]
            ] []
        ]
    it "parses backticked infix constructor declarations" $
      moduleAs "data P = Int `P` (Int -> Int)" `shouldBe`
        Right "data P = P Int (Int -> Int)\n"
    it "prints infix constructor declarations infix" $
      moduleAs "data L a = (a -> a) :+ L a | Nil" `shouldBe`
        Right "data L a = (a -> a) :+ L a | Nil\n"
    it "rejects precedences above 9" $
      moduleAs "infixl 10 +" `shouldSatisfy` isLeft'

  describe "modules" $ do
    it "have a header that lists the exports" $ do
      moduleAs "module Shapes\n  ( Shape(..)\n  , area, (<+>) ) where\nimport A\nf = 1\n" `shouldBe`
        Right "module Shapes (Shape(..), area, (<+>)) where\n\nimport A\n\nf = 1\n"
      moduleAs "module Shapes where\nf = 1\n" `shouldSatisfy` failsWith "a module has to say what it exports: module Shapes (...) where"
      moduleAs "module Geometry.Shapes () where\n" `shouldSatisfy` failsWith "the name of a module is a single word"
    it "have a header that starts at the left margin, with the rest of it to the right" $ do
      moduleAs " module Shapes () where\n" `shouldSatisfy` isLeft'
      moduleAs "module Shapes\n(f) where\n" `shouldSatisfy` isLeft'
      modulesAs "f = 1\n module A () where\n" `shouldSatisfy` isLeft'
      modulesAs "f = 1 module A () where\n" `shouldSatisfy` isLeft'
    it "follow each other in one text" $
      modulesAs "f = 1\nmodule A () where\nmodule B (g) where\nimport A as X (y)\ng = 2\n" `shouldBe`
        Right "f = 1\n\nmodule A () where\n\n\n\nmodule B (g) where\n\nimport A as X (y)\n\ng = 2\n"

  describe "names with a module" $ do
    it "are written without spaces around the dot" $ do
      exprAs "Shapes.area x" `shouldBe` Right "Shapes.area x"
      exprAs "Shapes . area" `shouldBe` Right "(Shapes . area)"
      exprAs "Shapes .area" `shouldBe` Right "(Shapes . area)"
      exprAs "Shapes. area" `shouldBe` Right "(Shapes . area)"
      exprAs "f.g . h" `shouldBe` Right "(f.g . h)"
      exprAs "Just.(f)" `shouldBe` Right "(Just . f)"
    it "can be constructors, operators and types" $ do
      exprAs "S.Square 1 S.:+ x S.<+> (S.+) `S.f` S.-1" `shouldSatisfy` isLeft'
      exprAs "S.Square 1 S.<+> (S.+) `S.f` (S.:+)" `shouldBe` Right "((S.Square 1 S.<+> (S.+)) `S.f` (S.:+))"
      exprAs "a S.. b" `shouldBe` Right "(a S.. b)"
      patAs "S.Square (x S.:+ S.Nil)" `shouldBe` Right "S.Square (x S.:+ S.Nil)"
      moduleAs "f : S.Shape -> Eff {S.Net | r} [S.Side]\n" `shouldBe` Right "f : S.Shape -> Eff {S.Net | r} [S.Side]\n"
    it "can't be defined" $ do
      moduleAs "S.f x = 1\n" `shouldSatisfy` isLeft'
      moduleAs "f S.x = 1\n" `shouldSatisfy` isLeft'

  describe "expressions" $ do
    it "parses application left-associatively" $
      exprAs "f x (g y) z" `shouldBe` Right "f x (g y) z"
    it "parses lambdas, extending as far right as possible" $
      exprAs "\\x (Just y) -> x + y" `shouldBe` Right "\\x (Just y) -> (x + y)"
    it "parses if, tuples, lists and unit" $
      exprAs "if c then (1, 'a', \"s\") else ([], [x, y], ())" `shouldBe`
        Right "if c then (1, 'a', \"s\") else ([], [x, y], ())"
    it "parses operators as values" $
      exprAs "foldr (+) 0 ((::) x [])" `shouldBe` Right "foldr (+) 0 ((::) x [])"
    it "parses type annotations, which bind loosest" $
      exprAs "f x + 1 : Int" `shouldBe` Right "((f x + 1) : Int)"
    it "parses hex integers" $
      exprAs "0xFF" `shouldBe` Right "255"

  describe "literals" $ do
    it "decodes escapes in strings" $
      case declsOf "s = \"a\\n\\t\\\\\\\"\\u{1F600}\\u{0}\"" of
        Right [DFun _ _ [Clause _ [] (Rhs _ (Unguarded (ELit _ (LString t))) [])]] ->
          t `shouldBe` "a\n\t\\\"\x1F600\0"
        other -> expectationFailure ("unexpected: " <> show other)
    it "re-escapes what needs escaping when printing" $
      exprAs "\"tab\\there \\u{7} \\u{e9}\"" `shouldBe` Right "\"tab\\there \\u{7} \233\""
    it "parses character literals, including quotes" $
      exprAs "['x', '\\'', '\"']" `shouldBe` Right "['x', '\\'', '\"']"
    it "rejects surrogate code points" $
      exprAs "'\\u{D800}'" `shouldSatisfy` isLeft'

  describe "lexical details" $ do
    it "skips line comments and nested block comments" $
      moduleAs "-- a comment\nx = 1 {- one {- two -} still one -} + 2 -- trailing\n" `shouldBe`
        Right "x = (1 + 2)\n"
    it "treats -- followed by a symbol as an operator, not a comment" $
      exprAs "a --> b" `shouldBe` Right "(a --> b)"
    it "allows keywords as prefixes of identifiers" $
      exprAs "lettuce of' iffy" `shouldBe` Right "lettuce of' iffy"
    it "rejects keywords as identifiers" $
      moduleAs "let = 1" `shouldSatisfy` isLeft'

    it "allows other than ASCII characters only in strings, characters and comments" $ do
      moduleAs "x = (\"\246\", '\246') -- \246 {-\n{- \246 -}\n" `shouldBe` Right "x = (\"\246\", '\246')\n"
      for_ ["gr\246\223e = 1\n", "\246 = 1\n", "x = \1072\n", "x =\160\&1\n", "x = 1 \8800 2\n"] $ \src ->
        moduleAs src `shouldSatisfy` either (T.isInfixOf "only ASCII characters can be used here") (const False)

  describe "layout" $ do
    it "does not accept explicit semicolons (yet)" $
      exprAs "let x = 1; in x" `shouldSatisfy` isLeft'  -- no explicit semicolons (yet)
    it "parses one-line let and case" $
      exprAs "let x = 1 in case x of A -> 2" `shouldBe`
        Right "let x = 1\nin case x of\n     A -> 2"
    it "takes the alternatives of a lambda case like those of a case" $ do
      exprAs "\\case A -> 2" `shouldBe` Right "\\case\n  A -> 2"
      moduleAs "f = g (\\case\n  A x | x -> 1\n      | y -> 2\n  _ -> 3) z\n" `shouldBe`
        Right "f = g (\\case\n         A x\n           | x -> 1\n           | y -> 2\n         _ -> 3) z\n"
      exprAs "m >>= \\case\n  A -> \\case\n    B -> 1\n  C -> 2" `shouldBe`
        Right "(m >>= (\\case\n          A -> \\case\n                 B -> 1\n          C -> 2))"
    it "has no lambda case with arguments of its own, an 'of', or less indented alternatives" $
      for_ ["f = \\x case\n  A -> 1\n", "f = \\case of\n  A -> 1\n", "f = \\case x of\n  A -> 1\n", "f = \\case\nA -> 1\n"] $ \src ->
        moduleAs src `shouldSatisfy` isLeft'
    it "continues an item on more-indented lines" $
      moduleAs "f = g\n  x\n    y\n\ng = 1\n" `shouldBe` Right "f = g x y\n\ng = 1\n"
    it "ends a block when a line is indented less than its items" $
      -- '+ 3' is outside the case: it applies to the whole case expression.
      moduleAs "f x = case x of\n        A -> 1\n        B -> 2\n    + 3\n" `shouldBe`
        Right "f x = ((case x of\n          A -> 1\n          B -> 2) + 3)\n"
    it "closes nested blocks one level at a time" $
      moduleAs (T.unlines
        [ "f x = case x of"
        , "  A -> case y of"
        , "    B -> 1"
        , "    C -> 2"
        , "  D -> 3"
        ]) `shouldBe` Right (T.unlines
        [ "f x = case x of"
        , "        A -> case y of"
        , "               B -> 1"
        , "               C -> 2"
        , "        D -> 3"
        ])
    it "allows 'in' in the column of the let's items" $
      exprAs "let\n  x = 1\n  in x" `shouldBe` Right "let x = 1\nin x"
    it "attaches where to the equation, not to a case alternative" $
      case declsOf "f = case x of\n      A -> y\n  where\n    y = 2\n" of
        Right [DFun _ _ [Clause _ [] (Rhs _ (Unguarded (ECase _ _ [CaseAlt _ _ (Rhs _ _ altWhere)])) eqWhere)]] -> do
          length altWhere `shouldBe` 0
          length eqWhere `shouldBe` 1
        other -> expectationFailure ("unexpected: " <> show other)
    it "ends a block at a comma that can't continue its last item" $
      -- Regression: the fixity declaration used to swallow the tuple's comma.
      exprAs "(case e of p -> x where infix 4 ==, y)" `shouldBe`
        Right "(case e of\n   p -> x\n     where\n       infix 4 ==, y)"
    it "counts columns in code points, so wide characters don't shift layout" $
      -- Regression: megaparsec >= 9.7 counts these as two columns each.
      moduleAs "x = (\"\54620\44544\", let a = 1\n               b = 2\n           in a)\n" `shouldBe`
        Right "x = (\"\54620\44544\", let a = 1\n               b = 2\n           in a)\n"
    it "expands tabs to the next multiple of 8" $
      moduleAs "x = let a = 1\n\tb = 2\n    in a\n" `shouldBe`
        Right "x = let a = 1\n        b = 2\n    in a\n"
    it "rejects an alternative indented less than the first" $
      moduleAs "f = case x of\n  A -> 1\n B -> 2\n" `shouldSatisfy` isLeft'
    it "rejects a top-level declaration that is not in column 1's block" $
      moduleAs "x = 1\n  y = 2\n" `shouldSatisfy` isLeft'

  describe "the : / :: swap" $ do
    it "uses : for signatures and annotations" $
      declsOf "f : Int\nx = (y : Int)\n" `shouldBe` Right
        [ DSig noSpan [n "f"] (TCon noSpan (n "Int"))
        , DFun noSpan (n "x")
            [ Clause noSpan [] (Rhs noSpan (Unguarded (EAnn noSpan (EVar noSpan (n "y")) (TCon noSpan (n "Int")))) []) ]
        ]
    it "uses :: as the (constructor) cons operator" $
      exprAs "x :: xs" `shouldBe` Right "(x :: xs)"
    it "parses an annotation without spaces" $
      exprAs "x:Int" `shouldBe` Right "(x : Int)"
    it "parses cons without spaces" $
      exprAs "x::xs" `shouldBe` Right "(x :: xs)"
    it "treats (::) as a constructor" $
      exprAs "(::)" `shouldBe` Right "(::)"
    it "rejects : as an operator or operator name" $ do
      exprAs "(:)" `shouldSatisfy` isLeft'
      moduleAs "infixr 5 :" `shouldSatisfy` isLeft'
    it "still allows other operators starting with :" $
      exprAs "a :+ b :| c" `shouldBe` Right "((a :+ b) :| c)"

  describe "annotations in guards" $ do
    it "ends the type at a case guard's arrow" $
      exprAs "case x of\n  y | p : Bool -> z" `shouldBe`
        exprAs "case x of\n  y | (p : Bool) -> z"
    it "allows applied types" $
      exprAs "case x of\n  y | p : F Bool -> z" `shouldBe`
        exprAs "case x of\n  y | (p : F Bool) -> z"
    it "ends the type at the arrow after a lambda, let or if" $ do
      exprAs "case x of\n  y | \\q -> q : T -> z" `shouldBe`
        exprAs "case x of\n  y | (\\q -> (q : T)) -> z"
      exprAs "case x of\n  y | let q = 1 in q : T -> z" `shouldBe`
        exprAs "case x of\n  y | (let q = 1 in (q : T)) -> z"
      exprAs "case x of\n  y | if a then b else c : T -> z" `shouldBe`
        exprAs "case x of\n  y | (if a then b else (c : T)) -> z"
    it "still allows function types in an equation's guard" $
      moduleAs "f\n  | p : A -> B = z\n" `shouldBe` moduleAs "f\n  | (p : A -> B) = z\n"
    it "still allows function types in a case alternative's body" $
      exprAs "case x of\n  y | p -> z : A -> B" `shouldBe`
        exprAs "case x of\n  y | p -> (z : A -> B)"

  describe "long lines" $
    -- Regression: computing columns used to rescan the line for every token.
    it "parses a 100k-element single-line list promptly" $ do
      let src = "x = [" <> T.intercalate ", " (replicate 100000 "1") <> "]\n"
      done <- timeout 20000000 (evaluate (either (const False) (const True) (programOf src)))
      done `shouldBe` Just True

  describe "patterns" $ do
    it "parses nested constructor, tuple, list and literal patterns" $
      patAs "Pair (Just _) [x, 'c', \"s\", 3] :: (a, b) :: ()" `shouldBe`
        Right "(Pair (Just _) [x, 'c', \"s\", 3] :: ((a, b) :: ()))"

  describe "the example program" $
    it "round-trips examples/basics.prim" $ do
      src <- readFile "examples/basics.prim"
      case programOf src of
        Left err -> expectationFailure (cs err)
        Right m  -> map stripSpans (programOf (renderModule m)) `shouldBe` Right (stripSpans m)
  where
    clauseCount = \case
      DFun _ name clauses -> Just (name, length clauses)
      _                   -> Nothing
