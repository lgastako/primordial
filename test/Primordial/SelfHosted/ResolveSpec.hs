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

import Test.Hspec       ( Spec
                        , describe
                        , it
                        , shouldBe
                        , shouldSatisfy
                        )
import Test.QuickCheck  ( Property
                        , conjoin
                        , counterexample
                        , forAll
                        , ioProperty
                        , property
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
import Primordial.SelfHosted.Programs ( genNames
                                      )
import Primordial.SelfHosted.Run   ( applied
                                   , frontEnd
                                   , ourPrograms
                                   , preparedBase
                                   , quoted
                                   , usingAll
                                   )
import Primordial.SelfHosted.Shown ( difference
                                   , shown
                                   )
import Primordial.Syntax           ( parseFlatModules )
import Primordial.Syntax.AST       ( compilerModules )
import Primordial.Syntax.Scope     ( ScopeError(..)
                                   , scopeMessage
                                   )

-- * Comparing

-- | What the language makes of each program: its modules and what is wrong with them, or why it didn't get to that.
resolved :: [Text] -> IO (Either Text [Text])
resolved programs = do
  base <- preparedBase
  applied frontEnd
    [ "import Fixity (FixityError(..))", "import Lexer (Place(..))", "import Load (Problem(..))", "import Errors (ScopeError(..))"
    , "import Syntax (Span(..), Module(..))"
    , "base = " <> base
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
prop_selfHostedResolve = withMaxSuccess 1 . forAll (vectorOf 300 genNames) $ \programs -> ioProperty $ do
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

-- * Examples

spec_selfHostedResolve :: Spec
spec_selfHostedResolve = describe "name resolution and scope check in the language itself" $ do
  it "makes the same of all of our programs, and of what comes with the compiler" $ do
    programs <- (usingAll :) <$> ourPrograms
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
