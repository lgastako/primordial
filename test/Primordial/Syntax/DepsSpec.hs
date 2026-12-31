{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Primordial.Syntax.DepsSpec
  ( spec_deps
  ) where

import Primordial.Prelude

import Test.Hspec ( Expectation
                  , Spec
                  , describe
                  , it
                  , shouldBe
                  )

import qualified Data.Text as T

import Primordial.SelfHosted.Run ( applied )

-- | What this function, from declarations to a string, makes of some sources.
finds :: Text -> [(Text, Text)] -> Expectation
finds function cases = do
  found <- applied ["Lexer", "Syntax", "Parser", "Fixity", "Deps"]
    [ "import Deps (bindingGroups, usedOf)", "import Fixity (defaultFixities, resolveFixities)", "import List", "import Parser (parseModules)", "import Set"
    , "import Syntax (Module(..), Decl(..), Name(..), unName)"
    , "declarations : String -> [Decl]"
    , "declarations src = case parseModules src of"
    , "  Ok (m :: _) -> (case resolveFixities defaultFixities m of"
    , "    Ok (Module _ _ ds) -> ds"
    , "    Err _ -> [])"
    , "  _ -> []"
    , "groups : [Decl] -> String"
    , "groups ds = intercalate \", \" (map (\\g -> intercalate \" \" (List.sort (concatMap (\\case"
    , "  DFun _ n _ -> [unName n]"
    , "  _ -> []) g))) (bindingGroups ds))"
    , "free : [Decl] -> String"
    , "free ds = intercalate \" \" (map unName (concatMap (\\d -> Set.toList (usedOf (Set.fromList (map Name candidates)) d)) ds))"
    , "candidates : [String]"
    , "candidates = [" <> T.intercalate ", " [ "\"" <> v <> "\"" | v <- T.words "a b c f g h i p q r s t w x y z + > Just" ] <> "]" ]
    ("(\\s -> " <> function <> " (declarations s))") (map fst cases)
  map (zip (map fst cases)) found `shouldBe` Right cases

spec_deps :: Spec
spec_deps = do
  -- The sorted names of each group, one after another.
  describe "binding groups" $ do
    it "come after those that they use, with those that use each other in one" $ finds "groups"
      [ ("a = b\nb = c\nc = 1\n", "c, b, a")
      , ("f n = f n\n", "f")
      , ("main = isEven 1\nisEven n = isOdd n\nisOdd n = isEven n\n", "isEven isOdd, main")
      -- f uses g in a guard and h in a where block.
      , ("f x\n  | g x = 1\n  where\n    y = h\nh = 2\ng _ = True\n", "h, g, f")
      , ("(+++) a b = a\nf = 1 +++ 2\n", "+++, f") ]
    it "don't count references to what has a signature" $ finds "groups"
      [ ("f : Int\nf = g\ng = f\n", "g, f")
      , ("f, g : Int\nf = g\ng = f\nh = f\n", "h, g, f") ]
    -- If these counted, each would be in one group with f.
    it "don't count other things of the same name" $ finds "groups"
      [ ("f = g\ng f = f\n", "g, f")
      , ("f = h\nh = let f = 2 in f\n", "h, f")
      , ("f = k\nk = \\f -> f\n", "k, f")
      , ("f = m\nm = case 1 of f -> f\n", "m, f")
      , ("f = g\ng = f\n  where\n    f = 2\n", "g, f") ]
  -- All that these definitions use, in alphabetical order.
  describe "free variables" $ do
    it "are variables and operators, but not constructors" $ finds "free"
      [ ("it = x + f y\n", "+ f x y")
      , ("it = Just x\n", "x")
      , ("it = ([a], (b, c) : T)\n", "a b c") ]
    it "are not bound further inside" $ finds "free"
      [ ("it = \\x (Just y) -> x + y + z\n", "+ z")
      , ("it = let f = g f\n         h = 1\n     in f h i\n", "g i")
      , ("it = case x of\n  Just y | y > z -> y\n  _ -> w\n", "> w x z")
      -- A where block scopes over the guards.
      , ("it = case x of\n  y | p -> q\n    | r -> s\n    where\n      p = y\n      q = t\n", "r s t x") ]
