{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.TypecheckSpec
  ( prop_totalOnGeneratedModules
  , spec_typecheck
  ) where

import Primordial.Prelude hiding ( TypeError )

import Test.Hspec      ( Spec
                       , describe
                       , it
                       , shouldBe
                       )
import Test.QuickCheck ( Property
                       , forAll
                       )

import qualified Data.Map.Strict as Map
import qualified Data.Text       as T

import Primordial.Compile        ( checkProgram
                                 , checkedDefinitions
                                 )
import Primordial.Syntax.AST     ( Name( Name ) )
import Primordial.Syntax.Gen     ( genModule )
import Primordial.Syntax.Helpers ( programOf )
import Primordial.Syntax.Scope   ( ScopeError( ScopeError )
                                 , builtinScope
                                 , checkModule
                                 )
import Primordial.Typecheck      ( TypeError( TypeError )
                                 , renderScheme
                                 , renderTypeErrors
                                 , typeCheck
                                 )

-- | The inferred type of a top-level name, or the messages of the errors:
-- parse and scope errors are shown too, so they can't go unnoticed.
typeIn :: Text -> Text -> Either [Text] Text
typeIn name src = do
  types <- typesOf src
  maybe (Left ["no such binding: " <> name]) Right (lookupName types)
  where
    lookupName = map snd . find ((== name) . fst)

-- | Every top-level name with its inferred type.
typesOf :: Text -> Either [Text] [(Text, Text)]
typesOf src = case programOf src of
  Left err -> Left ["PARSE ERROR: " <> err]
  Right m -> case checkModule builtinScope m of
    errs@(_ : _) -> Left [ "SCOPE ERROR: " <> msg | ScopeError _ msg <- errs ]
    []           -> case typeCheck m of
      Left errs -> Left [ msg | TypeError _ msg <- errs ]
      Right ts  -> Right [ (n, renderScheme s) | (Name n, s) <- Map.toList ts ]

-- | Whether the type errors of a module include one starting with the text.
failsWith :: Text -> Text -> Bool
failsWith msg src = case typesOf src of
  Left errs -> any (msg `T.isPrefixOf`) errs
  Right _   -> False

-- | The checker handles every form of syntax: it neither crashes nor loops.
prop_totalOnGeneratedModules :: Property
prop_totalOnGeneratedModules = forAll genModule $ \m -> case typeCheck m of
  Left errs -> T.length (renderTypeErrors "<generated>" errs) >= 0
  Right ts  -> Map.size ts >= 0

spec_typecheck :: Spec
spec_typecheck = do
  describe "inference" $ do
    it "infers literals" $ do
      typeIn "a" "a = 1\n" `shouldBe` Right "Int"
      typeIn "a" "a = 'c'\n" `shouldBe` Right "Char"
      typeIn "a" "a = \"s\"\n" `shouldBe` Right "String"
    it "infers the identity function" $
      typeIn "f" "f x = x\n" `shouldBe` Right "forall a. a -> a"
    it "infers a constant function" $
      typeIn "f" "f x y = x\n" `shouldBe` Right "forall a b. a -> b -> a"
    it "infers composition" $
      typeIn "f" "f g h x = g (h x)\n"
        `shouldBe` Right "forall a b c. (a -> b) -> (c -> a) -> c -> b"
    it "infers arithmetic" $
      typeIn "f" "f x = x * 2 + 1\n" `shouldBe` Right "Int -> Int"
    it "infers negation" $
      typeIn "f" "f x = - x\n" `shouldBe` Right "Int -> Int"
    it "infers comparisons at any type" $
      typeIn "f" "f x y = x < y\n" `shouldBe` Right "forall a. a -> a -> Bool"
    it "infers tuples and the unit" $ do
      typeIn "f" "f x = (x, 'c', ())\n" `shouldBe` Right "forall a. a -> (a, Char, ())"
      typeIn "f" "f (a, b) = (b, a)\n" `shouldBe` Right "forall a b. (a, b) -> (b, a)"
    it "infers lists" $ do
      typeIn "f" "f x = [x, x]\n" `shouldBe` Right "forall a. a -> [a]"
      typeIn "f" "f x xs = x :: xs\n" `shouldBe` Right "forall a. a -> [a] -> [a]"
      typeIn "f" "f xs = case xs of\n  [] -> 0\n  _ :: rest -> 1\n"
        `shouldBe` Right "forall a. [a] -> Int"
    it "infers if, with a Bool condition" $
      typeIn "f" "f b = if b then 1 else 2\n" `shouldBe` Right "Bool -> Int"
    it "infers guards, where bindings and otherwise" $
      typeIn "f" "f n\n  | n < 0 = \"neg\"\n  | otherwise = g big\n  where\n    big = n > 100\n    g b = if b then \"big\" else \"small\"\n"
        `shouldBe` Right "Int -> String"
    it "infers an operator section written as a lambda" $
      typeIn "f" "f = \\x -> x + 1\n" `shouldBe` Right "Int -> Int"
    it "infers user operators and backticks" $ do
      typeIn "f" "infixr 5 +++\n(+++) : [a] -> [a] -> [a]\nxs +++ ys = xs ++ ys\nf = [1] +++ [2]\n"
        `shouldBe` Right "[Int]"
      typeIn "f" "f = 7 `div` 2\n" `shouldBe` Right "Int"

  describe "let-polymorphism" $ do
    it "generalises let bindings" $
      typeIn "f" "f = let i x = x in (i 1, i \"s\")\n" `shouldBe` Right "(Int, String)"
    it "generalises where bindings" $
      typeIn "f" "f = (i 1, i 'c')\n  where\n    i x = x\n" `shouldBe` Right "(Int, Char)"
    it "generalises top-level bindings" $
      typeIn "f" "i x = x\nf = (i 1, i 'c')\n" `shouldBe` Right "(Int, Char)"
    it "does not generalise lambda-bound variables" $
      failsWith "type mismatch" "f = \\x -> (x 1, x \"s\")\n" `shouldBe` True
    it "does not generalise variables free in the environment" $
      failsWith "type mismatch" "f y = let g x = y in (g 1 + 1, g 1 ++ [1])\n" `shouldBe` True
    it "treats mutually recursive bindings as one group" $
      typeIn "even'" "even' n = if n == 0 then True else odd' (n - 1)\nodd' n = if n == 0 then False else even' (n - 1)\n"
        `shouldBe` Right "Int -> Bool"
    it "infers recursive functions" $
      typeIn "len" "len xs = case xs of\n  [] -> 0\n  _ :: t -> 1 + len t\n"
        `shouldBe` Right "forall a. [a] -> Int"

  describe "data types" $ do
    it "gives constructors their types" $ do
      typeIn "f" "data Maybe a = Nothing | Just a\nf = Just\n"
        `shouldBe` Right "forall a. a -> Maybe a"
      typeIn "f" "data P a b = P a b\nf = P 1\n" `shouldBe` Right "forall a. a -> P Int a"
    it "checks constructor patterns" $
      typeIn "f" "data Maybe a = Nothing | Just a\nf m = case m of\n  Nothing -> 0\n  Just x -> x\n"
        `shouldBe` Right "Maybe Int -> Int"
    it "handles recursive and parameterised types" $
      typeIn "len" "data List a = Nil | Cons a (List a)\nlen xs = case xs of\n  Nil -> 0\n  Cons _ r -> 1 + len r\n"
        `shouldBe` Right "forall a. List a -> Int"
    it "handles mutually recursive types" $
      typeIn "f" "data A = A B | Z\ndata B = B A\nf = A (B Z)\n" `shouldBe` Right "A"
    it "expands type synonyms" $ do
      typeIn "f" "type Pair a b = (a, b)\nf : Pair Int Char\nf = (1, 'c')\n"
        `shouldBe` Right "(Int, Char)"
      typeIn "f" "type Id a = a\ntype Fn a = Id a -> Id a\nf : Fn Int\nf x = x\n"
        `shouldBe` Right "Int -> Int"
    it "rejects constructors with the wrong field types" $
      failsWith "type mismatch" "data P = P Int\nf = P 'c'\n" `shouldBe` True
    it "rejects types applied to the wrong number of arguments" $ do
      failsWith "type 'Maybe' takes 1 argument" "data Maybe a = Nothing | Just a\nf : Maybe\nf = Nothing\n"
        `shouldBe` True
      failsWith "type 'Int' takes 0 arguments" "f : Int Int\nf = 1\n" `shouldBe` True
      failsWith "type 'P' takes 2 arguments" "type P a b = (a, b)\nf : P Int\nf = (1, 2)\n"
        `shouldBe` True

  describe "signatures and annotations" $ do
    it "uses a signature as the binding's type" $
      typeIn "f" "f : Int -> Int\nf x = x\n" `shouldBe` Right "Int -> Int"
    it "accepts a signature that is less general than the inferred type" $
      typeIn "f" "f : Int -> Int\nf x = x\n" `shouldBe` Right "Int -> Int"
    it "keeps the names of a signature's variables" $
      typeIn "f" "f : b -> a -> b\nf x y = x\n" `shouldBe` Right "forall b a. b -> a -> b"
    it "rejects a binding less general than its signature" $ do
      failsWith "type mismatch" "f : a -> a\nf x = 1\n" `shouldBe` True
      failsWith "type mismatch" "f : a -> b -> a\nf x y = y\n" `shouldBe` True
    it "rejects a signature that disagrees with the binding" $
      failsWith "type mismatch" "f : Int -> Bool\nf x = x\n" `shouldBe` True
    it "allows polymorphic recursion when there is a signature" $
      typeIn "f" "data N a = Leaf a | Nest (N [a])\nf : N a -> Int\nf n = case n of\n  Leaf _ -> 0\n  Nest m -> 1 + f m\n"
        `shouldBe` Right "forall a. N a -> Int"
    it "lets a signed binding be used before it is defined, at its declared type" $
      typeIn "g" "f : a -> a\nf x = x\ng = (f 1, f 'c')\n" `shouldBe` Right "(Int, Char)"
    it "checks signed bindings in let and where" $ do
      typeIn "f" "f = let i : a -> a\n        i x = x\n    in (i 1, i 'c')\n" `shouldBe` Right "(Int, Char)"
      failsWith "type mismatch" "f = let i : a -> a\n        i x = 1\n    in i\n" `shouldBe` True
    it "stops a signature's variable from escaping" $
      failsWith "the type variable 'a' would escape" "f x = let g : a -> a\n          g y = x\n      in g\n"
        `shouldBe` True
    it "checks annotations" $ do
      typeIn "f" "f = (1 : Int)\n" `shouldBe` Right "Int"
      typeIn "f" "f = ((\\x -> x) : a -> a) 1\n" `shouldBe` Right "Int"
      failsWith "type mismatch" "f = (1 : Bool)\n" `shouldBe` True
      failsWith "type mismatch" "f = (1 : a)\n" `shouldBe` True
    it "stops an annotation's variable from escaping" $
      failsWith "the type variable 'a' would escape" "f x = (x : a)\n" `shouldBe` True

  describe "rows of effects" $ do
    it "infers the effects of a computation, open to more" $ do
      typeIn "f" (rows "f x = bind (useA x) (\\_ -> useB x)\n")
        `shouldBe` Right "forall a. Int -> Eff {A, B | a} ()"
      typeIn "f" (rows "f = done 1\n") `shouldBe` Right "forall a. Eff a Int"
    it "keeps to the effects of a signature" $ do
      typeIn "f" (rows "f : Int -> Eff {B, A} ()\nf x = bind (useA x) (\\_ -> useB x)\n")
        `shouldBe` Right "Int -> Eff {A, B} ()"
      failsWith "the effect B is not allowed here"
        (rows "f : Int -> Eff {A} ()\nf x = bind (useA x) (\\_ -> useB x)\n") `shouldBe` True
      failsWith "the effect A is not allowed here" (rows "f : Int -> Eff {} ()\nf x = useA x\n") `shouldBe` True
      failsWith "the effect A is not allowed here" (rows "f : Int -> Eff r ()\nf x = useA x\n") `shouldBe` True
    it "rejects a variable of a signature where there can't be any more effects" $ do
      let mismatch src = (src, failsWith "type mismatch" (rows src)) `shouldBe` (src, True)
      mismatch "f : Eff r () -> Eff {} ()\nf x = x\n"
      mismatch "f : Eff {A | r} () -> Eff {A} ()\nf x = x\n"
      mismatch "f : (Eff {} () -> Int) -> Eff r () -> Int\nf k x = k x\n"
      mismatch "f : (Eff r () -> Int) -> Eff {} () -> Int\nf k = k\n"
      typeIn "f" (rows "f : Eff {} () -> Eff r ()\nf x = x\n") `shouldBe` Right "forall r. Eff {} () -> Eff r ()"
    it "lets a signature allow more than is used" $
      typeIn "f" (rows "f : Eff {A, B} ()\nf = useA 1\n") `shouldBe` Right "Eff {A, B} ()"
    it "uses a computation where more is allowed, wherever its value is passed on" $ do
      let ok src = typeIn "g" (rows src) `shouldBe` Right "Int -> Eff {A, B} ()"
          g body = "g : Int -> Eff {A, B} ()\ng x = " <> body <> "\n"
      ok (g "useA x")
      ok (g "if x == 1 then useA x else useB x")
      ok (g "case x of\n  1 -> useA x\n  _ -> useB x")
      ok (g "case [useA x, useB x] of\n  e :: _ -> e\n  [] -> done ()")
      ok (g "case (useA, useB) of\n  (a, b) -> bind (a x) (\\_ -> b x)")
      ok (g "let h : Int -> Eff {A} ()\n          h y = useA y\n    in bind (h x) (\\_ -> useB x)")
      ok (g "bind (bind (useA x) (\\_ -> done 1)) useB")
      ok ("k : Eff {A} () -> Eff {A, B} ()\nk e = bind e (\\_ -> useB 1)\n" <> g "k (useA x)")
    it "does not let a function be called with more effects than it takes" $ do
      failsWith "the effect B is not allowed here"
        (rows "k : Eff {A} () -> Int\nk e = 1\nf = k (useB 1)\n") `shouldBe` True
      failsWith "the effect B is not allowed here"
        (rows "h : (Int -> Eff {A} ()) -> Int\nh e = 1\nf = h (\\x -> bind (useA x) useC)\nuseC : () -> Eff {B} ()\nuseC _ = useB 1\n")
        `shouldBe` True
    it "only adds effects where a type produces values" $ do
      let sink = "data Sink r = Sink (Eff r () -> Int)\ns : Sink {A}\ns = Sink (\\e -> 1)\nk : Sink {A, B} -> Int\nk x = 1\n"
          nested = "data Box r = Box (Sink r)\nb : Box {A}\nb = Box s\nl : Box {A, B} -> Int\nl x = 1\n"
          source = "data Source r = Source (Int -> Eff r ()) | More (Source r)\ns : Source {A}\ns = Source useA\nk : Source {A, B} -> Int\nk x = 1\n"
      failsWith "the effect B is not allowed here" (rows (sink <> "f = k s\n")) `shouldBe` True
      failsWith "the effect B is not allowed here" (rows (sink <> nested <> "f = l b\n")) `shouldBe` True
      typeIn "f" (rows (source <> "f = k s\n")) `shouldBe` Right "Int"
    it "keeps the effects of what is taken out of a value apart from those of its use" $
      typeIn "f" (rows (T.unlines
        [ "data Str r = End | Wait (Eff r (Str r))"
        , "keep : Str {A} -> Int"
        , "keep s = 1"
        , "f : Str {A} -> Eff {A, B} Int"
        , "f s = case s of"
        , "  End -> done 0"
        , "  Wait next -> bind next (\\more -> bind (useB 1) (\\_ -> done (keep more)))" ]))
        `shouldBe` Right "Str {A} -> Eff {A, B} Int"
    it "does the same for a value that comes out of a computation" $
      typeIn "f" (rows (T.unlines
        [ "data Str r = End | Wait (Eff r (Str r))"
        , "keep : Str {A} -> Int"
        , "keep s = 1"
        , "open : Int -> Eff {A} (Str {A})"
        , "open n = done End"
        , "f : Bool -> Eff {A, B} Int"
        , "f b = bind (if b then open 1 else done End) (\\s -> case s of"
        , "  Wait next -> bind next (\\more -> bind (useB 1) (\\_ -> done (keep more)))"
        , "  End -> done (keep s))" ]))
        `shouldBe` Right "Bool -> Eff {A, B} Int"
    it "opens rows inside other types where a parameter has more effects" $
      typeIn "f" (rows "k : [(Int, Eff {A, B} ())] -> Int\nk es = 1\nes : [(Int, Eff {A} ())]\nes = [(1, useA 1)]\nf = k es\n")
        `shouldBe` Right "Int"
    it "passes on the effects of arguments" $ do
      let twice = "twice : Eff r a -> Eff {B | r} a\ntwice m = bind (useB 1) (\\_ -> wrap m)\nwrap : Eff r a -> Eff {B | r} a\nwrap m = wrap m\n"
      typeIn "f" (rows (twice <> "f = twice (useA 1)\n")) `shouldBe` Right "forall a. Eff {A, B | a} ()"
      failsWith "the effect A is not allowed here"
        (rows (twice <> "f : Eff {B} ()\nf = twice (useA 1)\n")) `shouldBe` True
    it "allows a synonym for a row" $
      typeIn "f" (rows "type Both = {A, B}\nf : Eff Both ()\nf = useB 1\n") `shouldBe` Right "Eff {A, B} ()"
    it "infers recursive computations" $
      typeIn "f" (rows "f n = if n == 0 then done () else bind (useA n) (\\_ -> f (n - 1))\n")
        `shouldBe` Right "forall a. Int -> Eff {A | a} ()"
    it "rejects what is not a row of effects" $ do
      failsWith "a row of effects can only be the argument" (rows "f : {A}\nf = f\n") `shouldBe` True
      failsWith "'List' can't be an effect" (rows "data List a = Nil\nf : Eff {List} ()\nf = f\n") `shouldBe` True
      failsWith "SCOPE ERROR: type not in scope: 'C'" (rows "f : Eff {C} ()\nf = f\n") `shouldBe` True
      failsWith "PARSE ERROR" (rows "f : Eff {a} ()\nf = f\n") `shouldBe` True

  describe "kinds" $ do
    let accepts src = typeIn "main" (rows (src <> "main = 1\n")) `shouldBe` Right "Int"
        rejects why src = (why, failsWith why (rows src)) `shouldBe` (why, True)
    it "rejects a row where a type belongs" $ do
      rejects "'Maybe' takes a type here, not a row of effects" "data Maybe a = No | Yes a\nf : Maybe {A} -> Int\nf _ = 1\n"
      rejects "'Eff' takes a type here" "f : Eff {A} {B}\nf = f\n"
      rejects "'Both' is a row of effects, which can only be the argument" "type Both = {A, B}\nf : Both\nf = f\n"
      rejects "'Both' is a row of effects" "type Both = {A, B}\nf : [Both] -> Int\nf _ = 1\n"
      rejects "'Both' is a row of effects" "type Both = {A, B}\ndata T = T Both\n"
      rejects "a row of effects can only be the argument" "f = (1 : {A})\n"
    it "rejects a type where a row belongs, and says what may have been meant" $ do
      rejects "'Eff' takes a row of effects here, not a type; did you mean {A}?" "f : Eff A ()\nf = f\n"
      rejects "'Eff' takes a row of effects here, not a type, as in {Console}" "f : Eff Int ()\nf = f\n"
      rejects "'Eff' takes a row of effects here" "f : Eff (A, B) ()\nf = f\n"
    it "rejects a variable that is used as both" $ do
      rejects "'a' can't be a type here, because it is a row" "f : Eff a a\nf = f\n"
      rejects "'r' can't be a type here" "f : r -> Eff {A | r} ()\nf = f\n"
      rejects "'r' can't be a type here" "data T r = T r (Eff r ())\n"
      rejects "'r' can't be a type here" "data T {r} = T r\n"
      rejects "'r' can't be a type here" "type T {r} = [r]\n"
    it "infers which parameters are rows" $ do
      let isRowIn d t = accepts (d <> "f : " <> t <> " -> Int\nf _ = 1\n")
          isTypeIn d t = rejects "'T' takes a type here" (d <> "f : " <> t <> " -> Int\nf _ = 1\n")
      isRowIn "data T r a = T (Eff r a)\n" "T {A} Int"
      isRowIn "data T r = T (Eff {A | r} ())\n" "T {B}"
      isRowIn "type T r = Int -> Eff r ()\n" "T {A}"
      isRowIn "type T r = U r\ndata U r = U (S r)\ntype S r = Eff r Int\n" "T {A}"
      isRowIn "type Same {r} = r\n" "Eff (Same {A}) ()"
      -- Declarations that refer to each other, whichever comes first.
      isRowIn "data T r = T (U r) | End\ndata U r = U (T r) (Eff r ())\n" "(T {A}, U {A})"
      isRowIn "data T r = T (T {A}) | End\n" "T {B}"
      isRowIn "data T r = T (U r)\ndata U r = U (T {A}) | End\n" "(T {B}, U {B})"
      -- Nothing says so, and uses elsewhere don't count.
      isTypeIn "data T r = T\n" "T {A}"
      isRowIn "data T {r} = T\n" "T {A}"
      rejects "'T' takes a type here, not a row of effects\n(if this parameter is meant for a row, mark it where the type is declared: data T {r} = ...)"
        "data T r = T\ndata U = U (T {A})\n"
    it "reports a mistake in a synonym once, however often it is used" $
      length (typeCheckMessages (rows "type T = Eff A ()\nf : T -> T\nf x = x\ng : T\ng = g\n")) `shouldBe` 1
    it "still allows a variable for a type constructor" $
      typeIn "g" "f : m a -> Int\nf _ = 1\ng = f [1]\n" `shouldBe` Right "Int"
    it "rejects arguments of a synonym that takes none" $
      rejects "type 'T' takes 0 arguments, but is given 1" "type T = Int\nf : T Int\nf = f\n"

  describe "type errors" $ do
    it "reports a mismatched argument at the argument" $
      case typeCheckMessages "f = 1 + 'c'\n" of
        [m] -> m `shouldBe` "t.prim:1:9: error:\n  type mismatch\n    expected: Int\n    actual:   Char\n"
        ms  -> ms `shouldBe` []
    it "reports applying a non-function" $
      failsWith "type mismatch" "f = 1 2\n" `shouldBe` True
    it "reports a non-Bool condition" $
      failsWith "type mismatch" "f = if 1 then 2 else 3\n" `shouldBe` True
    it "reports branches that disagree" $ do
      failsWith "type mismatch" "f b = if b then 1 else 'c'\n" `shouldBe` True
      failsWith "type mismatch" "f x = case x of\n  1 -> 'a'\n  _ -> \"b\"\n" `shouldBe` True
      failsWith "type mismatch" "f x\n  | x < 1 = 'a'\n  | otherwise = \"b\"\n" `shouldBe` True
    it "reports a pattern that doesn't fit the scrutinee" $
      failsWith "type mismatch" "f x = case x + 1 of\n  'c' -> 1\n  _ -> 2\n" `shouldBe` True
    it "reports an infinite type" $
      failsWith "occurs check" "f x = x x\n" `shouldBe` True
    it "reports a non-Bool guard" $
      failsWith "type mismatch" "f x\n  | x + 1 = 1\n  | otherwise = 2\n" `shouldBe` True
    it "reports every broken binding, and nothing that follows from them" $ do
      let msgs = typeCheckMessages "a = 1 + 'c'\nb = a + 1\nc = if 1 then 2 else 3\n"
      length msgs `shouldBe` 2
    it "reports errors in source order" $
      map (T.takeWhile (/= '\n')) (typeCheckMessages "b = 1 + 'c'\na = if 1 then 2 else 3\n")
        `shouldBe` ["t.prim:1:9: error:", "t.prim:2:8: error:"]
    it "gives broken bindings a type that fits anywhere" $
      typeIn "g" "f = 1 + 'c'\ng = (f + 1, f ++ [1])\n" `shouldBe` Left ["type mismatch\n  expected: Int\n  actual:   Char"]

  describe "the example program" $ do
    it "type checks" $ do
      src <- readFile "examples/basics.prim"
      let types = Map.fromList . checkedDefinitions <$> checkProgram "examples/basics.prim" src
          typeOf' n = map renderScheme . Map.lookup n <$> types
      typeOf' "main" `shouldBe` Right (Just "Int")
      typeOf' "length" `shouldBe` Right (Just "forall a. List a -> Int")
      typeOf' "classify" `shouldBe` Right (Just "Int -> String")
      typeOf' "widen" `shouldBe` Right (Just "Int -> Rectangle -> Rectangle")

-- | The rendered errors of a module, as the command line shows them.
typeCheckMessages :: Text -> [Text]
typeCheckMessages src = case programOf src of
  Left err -> [err]
  Right m  -> case typeCheck m of
    Left errs -> [ renderTypeErrors "t.prim" [e] | e <- errs ]
    Right _   -> []

-- | A module with an effect type, two effects and a way to use each.
rows :: Text -> Text
rows src = T.unlines
  [ "data A"
  , "data B"
  , "data Eff {r} a = Done a | Perform Int (Int -> Eff r a)"
  , "done : a -> Eff r a"
  , "done x = Done x"
  , "bind : Eff r a -> (a -> Eff r b) -> Eff r b"
  , "bind (Done a) f = f a"
  , "bind (Perform n k) f = Perform n (\\r -> bind (k r) f)"
  , "useA : Int -> Eff {A} ()"
  , "useA n = Perform n (\\_ -> Done ())"
  , "useB : Int -> Eff {B} ()"
  , "useB n = Perform n (\\_ -> Done ())"
  ] <> src
