{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Types and their kinds in the language itself (@compiler/Types.prim@ and @compiler/Kinds.prim@), compared
-- with the Haskell compiler.
module Primordial.SelfHosted.KindsSpec
  ( prop_selfHostedKinds
  , prop_selfHostedTypes
  , spec_selfHostedKinds
  ) where

import Primordial.Prelude

import Test.Hspec      ( Spec
                       , describe
                       , it
                       , shouldBe
                       )
import Test.QuickCheck ( Gen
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

import qualified Data.List       as L
import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set
import qualified Data.Text       as T

import Primordial.Compile          ( Access( Exported )
                                   , Provided(..)
                                   , Resolved(..)
                                   , resolveProgram
                                   )
import Primordial.SelfHosted.Run   ( applied
                                   , frontEnd
                                   , ourPrograms
                                   , preparedBase
                                   , usingAll
                                   )
import Primordial.SelfHosted.Shown ( Shown(..)
                                   , difference
                                   )
import Primordial.Syntax.AST
import Primordial.Syntax.Builtins  ( builtinDataDecls
                                   , builtinPrimTypes
                                   )
import Primordial.Typecheck.Kinds  ( Kind(..)
                                   , KindSig(..)
                                   , inferClassKinds
                                   , inferKinds
                                   , varKinds
                                   )
import Primordial.Typecheck.Types

-- * Types

-- | How types are shown, several together and as schemes.
prop_selfHostedTypes :: Property
prop_selfHostedTypes = withMaxSuccess 1 . forAll (vectorOf 300 genCase) $ \cases -> ioProperty $ do
  found <- applied ["Lexer", "Syntax", "Helpers", "Types"]
    [ "import Set", "import Types (Ty(..), TyPred(..), Scheme(..), renderTys, renderScheme, metasOf, tyRow)", "import Syntax (Name(..))", "cases : [([Ty], Scheme)]"
    , "cases = " <> shown cases ]
    "\\_ -> intercalate \"\\n\" (map (\\(ts, s) -> show ((renderTys ts, renderScheme s, map metasOf ts), concatMap (\\t -> [tyRow (Set.fromList [Name \"L\"]) (Just t), tyRow Set.empty (Just t)]) ts)) cases)" [""]
  let wanted = [ shown ((renderTys ts, renderScheme s, map metasOf ts), concat [ [tyRow (Set.singleton (Name "L")) (Just t), tyRow Set.empty (Just t)] | t <- ts ]) | (ts, s) <- cases ]
  pure $ case T.lines . T.concat <$> found of
    Left e   -> counterexample (cs e) (property False)
    Right fs -> conjoin (counterexample "wrong number of results" (length fs == length cases) :
      [ counterexample (cs (difference f w)) (f == w) | (f, w) <- zip fs wanted ])
  where
    genCase = (\n ts s -> (take n ts, s)) <$> choose (0, 3) <*> vectorOf 3 (genTy 4) <*> genScheme

genScheme :: Gen Scheme
genScheme = do
  vs <- sublistOf ["a", "b", "r"]
  ps <- choose (0, 3) >>= \n -> vectorOf n (TyPred <$> elements [Name "Eq", Global "Prelude" "Eq", Global "A" "Eq"] <*> genTy 1)
  Forall (map Name vs) ps <$> genTy 4

genTy :: Int -> Gen Ty
genTy n
  | n <= 0    = frequency
      [ (3, genCon), (2, TyMeta <$> choose (0, 5)), (1, (\v -> TyRigid (Name v) 7) <$> elements ["a", "b"]), (1, TyBound . Name <$> elements ["a", "r"]) ]
  | otherwise = frequency
      [ (2, genTy 0), (3, tyFun <$> sub <*> sub), (2, tyList <$> sub), (2, elements [0, 2, 3, 4] >>= \k -> tyTuple <$> vectorOf k sub)
      , (1, elements ["(,)", "(,,)"] >>= \n' -> foldl' TyApp (TyCon (Name n')) <$> (choose (0, 4) >>= \k -> vectorOf k sub))
      , (3, TyApp <$> sub <*> sub)
      , (2, (\ls r -> tyRow (Set.fromList ls) r) <$> (choose (0, 3) >>= \k -> vectorOf k genName) <*> frequency [(1, pure Nothing), (2, Just <$> genTy 0)]) ]
  where
    sub     = genTy (n - 1)
    genCon  = TyCon <$> frequency [(4, genName), (1, elements (map Name ["->", "[]", "()", "(,)", "(,,)"]))]
    genName = elements [Name "Int", Name "Bool", Global "A" "T", Global "B" "T", Global "A" "Bool", Global "Prelude" "Eff", Global "Main" "Int"]

-- * Kinds

-- | The kinds of all types and classes that a program declares, and of the variables of its signatures. Also those of
-- what it uses of what comes with the compiler, if that is more than the prelude, whose kinds are only inferred once.
kindsOf :: [Text] -> IO (Either Text [Text])
kindsOf programs = do
  base <- preparedBase
  applied (frontEnd <> ["Helpers", "Kinds"])
    [ "import Map (Map)", "import Kinds (Kind(..), KindSig(..), inferKinds, inferClassKinds, varKinds)", "import Load", "import Builtins", "import Syntax (Name(..), Module(..), Decl(..), Type(..))", "base = " <> base
    , "outcome : String -> String"
    , "outcome s = case base `andNext` (\\b -> Load.load b s) of"
    , "  Err problem -> show problem"
    , "  Ok p -> let own = concatMap decls p.modules in case p.provided of"
    , "    [_] -> kinds ofPrelude own"
    , "    all -> let ds = concatMap (\\q -> decls q.contents) all in kinds builtin ds <> \"\\n\" <> kinds (inferKinds builtin ds) own"
    , "ofPrelude : Map Name KindSig"
    , "ofPrelude = case base `andNext` (\\b -> Load.load b \"\") of"
    , "  Err _ -> Map.empty"
    , "  Ok p -> inferKinds builtin (concatMap (\\q -> decls q.contents) p.provided)"
    , "decls : Module -> [Decl]"
    , "decls (Module _ _ ds) = ds"
    , "builtin : Map Name KindSig"
    , "builtin = let primitives = Map.fromList (map (\\n -> (n, KindSig [] KType)) Builtins.primitiveTypes)"
    , "  in Map.union (inferKinds primitives Builtins.dataTypes) primitives"
    , "andNext r f = r >>= f"
    , "kinds : Map Name KindSig -> [Decl] -> String"
    , "kinds others ds ="
    , "  let"
    , "    own = inferKinds others ds"
    , "    types = Map.union own (Map.union others builtin)"
    , "    classes = inferClassKinds types Map.empty ds"
    , "    plain sig = (sig.params, sig.result)"
    , "    vars t = map (\\(given, k) -> varKinds (\\n -> Map.lookup n types) (\\c -> Map.lookup c classes) given k t)"
    , "      [(Map.empty, KType), (Map.fromList [(Name \"a\", KRow), (Name \"f\", KFun KType KType)], KFun KType KType)]"
    , "  in show (map plain own) <> \"\\n\" <> show classes <> \"\\n\" <> show (map vars (concatMap signatures ds))"
    , "signatures : Decl -> [Type]"
    , "signatures d = case d of"
    , "  DSig _ _ t -> [t]"
    , "  DClass _ _ _ _ body -> concatMap signatures body"
    , "  _ -> []" ]
    "outcome" programs

expected :: Text -> Text
expected src = case resolveProgram Exported "t" src of
  Left e  -> e
  Right r ->
    let provided' = foldMap providedDecls (resolvedProvided r)
        own       = foldMap moduleDecls (resolvedModules r)
        more      = length (resolvedProvided r) > 1
    in (if more then kinds builtin provided' <> "\n" else "") <> kinds (inferKinds builtin provided') own
  where
    primitives = Map.fromList [ (n, KindSig [] KType) | n <- builtinPrimTypes ]
    builtin    = Map.union (inferKinds primitives builtinDataDecls) primitives
    kinds others ds =
      let
        own        = inferKinds others ds
        types      = Map.union own (Map.union others builtin)
        classes    = inferClassKinds types ds
        plain (KindSig ps k) = "(" <> listed (map kind ps) <> ", " <> kind k <> ")"
        vars t     = listed [ shownMap kind (varKinds types classes given k t)
          | (given, k) <- [(Map.empty, KType), (Map.fromList [(Name "a", KRow), (Name "f", KFun KType KType)], KFun KType KType)] ]
      in T.intercalate "\n" [ shownMap plain own, shownMap kind classes, listed (map vars (concatMap signatures ds)) ]
    listed xs = "[" <> T.intercalate ", " xs <> "]"
    shownMap f m = "Map.fromList " <> listed [ "(" <> shown k <> ", " <> f x <> ")" | (k, x) <- Map.toList m ]
    kind = \k -> case k of
      KType    -> "KType"
      KRow     -> "KRow"
      KFun a b -> T.unwords ["KFun", kindArg a, kindArg b]
      KVar i   -> "KVar " <> shownArg i
    kindArg k = case k of
      KFun _ _ -> "(" <> kind k <> ")"
      _        -> kind k
    signatures d = case d of
      DSig _ _ t          -> [t]
      DClass _ _ _ _ body -> concatMap signatures body
      _                   -> []

prop_selfHostedKinds :: Property
prop_selfHostedKinds = withMaxSuccess 1 . forAll (vectorOf 300 genProgram) $ \programs -> ioProperty $ do
  found <- kindsOf programs
  let wanted = map expected programs
      -- What the kinds of the program's own types and classes have in them.
      seen w = [ k | k <- ["KRow", "KFun"], k `T.isInfixOf` T.concat (map fst (drop 1 (map (T.breakOn ")]") (T.splitOn "Global \"Main\"" w)))) ]
  pure $ case found of
    Left e   -> counterexample (cs e) (property False)
    Right fs -> tabulate "kinds" (concatMap (map cs . seen) wanted) . conjoin $
      counterexample "wrong number of results" (length fs == length programs) :
      [ counterexample (cs (s <> "\n" <> difference f w)) (f == w && "Map.fromList" `T.isPrefixOf` w) | (s, f, w) <- L.zip3 programs fs wanted ]

-- | Declarations that refer to each other. Parameters are used as anything, also as different things.
genProgram :: Gen Text
genProgram = do
  n  <- choose (1, 5)
  ds <- for [1 .. n] $ \i -> do
    ps <- sublistOf ["a", "b", "r", "f"]
    let vars = if null ps then [] else ps
        t    = genType n vars (3 :: Int)
    marks <- for ps (\p -> frequency [(6, pure p), (if p == "r" then 2 else 0, pure ("{" <> p <> "}"))])
    frequency
      [ (3, (\ts -> T.unwords (["data T" <> show i] <> marks <> ["= C" <> show i] <> ts)) <$> (choose (0, 3) >>= \k -> vectorOf k t))
      , (2, (\u -> T.unwords (["type T" <> show i] <> marks <> ["=", u])) <$> t) ]
  k  <- choose (0, 3 :: Int)
  cls <- for [1 .. k] $ \i -> do
    supers <- sublistOf [ "K" <> show j | j <- [1 .. k], j /= i ]
    t      <- genType n ["a", "b", "f", "r"] 3
    ctx    <- elements ["", "Eq b => ", "Functor f => ", "K1 b => ", "K" <> show k <> " f => "]
    pure (T.unlines
      [ "class " <> (if null supers then "" else "(" <> T.intercalate ", " [ s <> " a" | s <- supers ] <> ") => ") <> "K" <> show i <> " a where"
      , "  m" <> show i <> " : " <> ctx <> "a' -> " <> t <> " -> a" ])
  sigs <- for [1 .. 2 :: Int] $ \i -> (\ctx t -> "s" <> show i <> " : " <> ctx <> t <> "\ns" <> show i <> " = s" <> show i)
    <$> elements ["", "Monad f => ", "(Eq a, Functor b) => "] <*> genType n ["a", "b", "f", "r"] 4
  pure (T.unlines (ds <> cls <> sigs))

genType :: Int -> [Text] -> Int -> Gen Text
genType types vars n
  | n <= 0    = frequency ((3, elements ["Int", "Bool", "Console"]) : [ (6, elements vars) | not (null vars) ])
  | otherwise = frequency $
      [ (2, genType types vars 0), (1, (\a b -> "(" <> a <> " -> " <> b <> ")") <$> sub <*> sub), (1, (\a -> "[" <> a <> "]") <$> sub)
      , (1, (\a b -> "(" <> a <> ", " <> b <> ")") <$> sub <*> sub)
      , (3, (\r a -> "(Eff " <> r <> " " <> a <> ")") <$> row <*> sub)
      , (2, (\c a -> "(" <> c <> " " <> a <> ")") <$> elements ["Maybe", "Result Int", "Handle", "Map Int"] <*> sub)
      , (5, (\i as -> "(" <> T.unwords (("T" <> show i) : as) <> ")") <$> choose (1, types) <*> (choose (0, 3) >>= \k -> vectorOf k (frequency [(3, sub), (1, row)]))) ]
      <> [ (4, (\v as -> "(" <> T.unwords (v : as) <> ")") <$> elements vars <*> (choose (1, 2) >>= \k -> vectorOf k sub)) | not (null vars) ]
  where
    sub = genType types vars (n - 1)
    row = frequency ([(1, pure "{Llm, Console}")] <> [ (3, elements vars) | not (null vars) ] <> [ (2, (\v -> "{Llm | " <> v <> "}") <$> elements vars) | not (null vars) ])

spec_selfHostedKinds :: Spec
spec_selfHostedKinds = describe "kinds in the language itself" $
  it "are the same for all of our programs" $ do
    programs <- (usingAll :) <$> ourPrograms
    found    <- kindsOf programs
    map (\fs -> length fs == length programs) found `shouldBe` Right True
    map (\fs -> [ difference f w | (f, w) <- zip fs (map expected programs), f /= w ]) found `shouldBe` Right []
