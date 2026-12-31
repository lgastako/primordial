{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections     #-}

-- | Programs of several modules, in one text and in several files.
module Primordial.ModulesSpec
  ( spec_modules
  ) where

import Primordial.Prelude

import Data.UUID.V4       ( nextRandom )
import System.Directory   ( createDirectory
                          , getTemporaryDirectory
                          , removePathForcibly
                          )
import System.Environment ( getExecutablePath )
import System.FilePath    ( takeDirectory
                          , (</>)
                          )
import System.Process     ( readProcessWithExitCode )
import Test.Hspec         ( Expectation
                          , Spec
                          , describe
                          , it
                          , shouldBe
                          , shouldSatisfy
                          )

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Text       as T

import Primordial.Own     ( checkFiles
                          , checkProgram
                          , compileProgram
                          )
import Primordial.Join    ( joinProgram )
import Primordial.Run     ( runMain )

infix 1 `gives`, `rejected`, `says`

gives :: [Text] -> Text -> Expectation
gives src expected = runMain (T.unlines src) >>= (`shouldBe` Right expected)

accepted :: [Text] -> Expectation
accepted src = void (checkProgram "t" (T.unlines src)) `shouldBe` Right ()

rejected :: [Text] -> Text -> Expectation
rejected src why =
  void (checkProgram "t" (T.unlines src)) `shouldSatisfy` either (T.isInfixOf why) (const False)

-- | A module to import: a type with constructors, an abstract one and an operator.
shapes :: [Text]
shapes =
  [ "module Shapes (Shape(..), Secret, secret, reveal, area, (<+>), Side) where"
  , "infixr 5 <+>"
  , "type Side = Int"
  , "data Shape = Square Side | Shape :+ Shape"
  , "data Secret = Secret Int"
  , "secret : Int -> Secret"
  , "secret n = Secret (hidden n)"
  , "reveal : Secret -> Int"
  , "reveal (Secret n) = n"
  , "hidden : Int -> Int"
  , "hidden n = n * 100"
  , "area : Shape -> Int"
  , "area (Square n) = n * n"
  , "area (a :+ b) = area a + area b"
  , "a <+> b = a - b" ]

-- | The files of a program, the first of which is the program itself.
joined :: [(FilePath, [Text])] -> Either Text (Text, Either Text ())
joined files = case files of
  []               -> Left "no files"
  (path, src) : more -> do
    let others :: Map FilePath Text
        others = Map.fromList [ (p, T.unlines t) | (p, t) <- more ]
        locate :: Text -> Identity (Maybe (FilePath, Text))
        locate name = pure (("d/" <> cs name <> ".prim",) <$> Map.lookup (cs name <> ".prim") others)
    (_, text) <- runIdentity (joinProgram locate path (T.unlines src))
    let named = [ (n, found) | (p, _) <- more, Just n <- [T.stripSuffix ".prim" (cs p)], Just found <- [runIdentity (locate n)] ]
    pure (text, void (checkFiles named path (T.unlines src)))

says :: [(FilePath, [Text])] -> Text -> Expectation
says files why = (joined files >>= snd) `shouldSatisfy` either (T.isInfixOf why) (const False)

spec_modules :: Spec
spec_modules = do
  describe "an import" $ do
    it "gives qualified names" $ do
      [ "import Shapes", "main = Shapes.area (Shapes.Square 3)", "" ] <> shapes `gives` "9"
      [ "import Shapes as S", "f : S.Shape -> S.Side", "f shape = case shape of", "  S.Square n -> n", "  a S.:+ b -> f a S.<+> f b S.<+> 1"
        , "main = f (S.Square 7 S.:+ S.Square 2)" ] <> shapes `gives` "6"
      [ "import Shapes", "f a = 1", "main = (Shapes.<+>) 5 (f `Shapes.area` 1)" ] <> shapes `rejected` "type mismatch"
    it "gives the names in its list plainly, and still the others" $
      [ "import Shapes (Shape(..), area)", "main = area (Square 3 :+ Square 1) + Shapes.reveal (Shapes.secret 1)" ] <> shapes `gives` "110"
    it "brings the fixity of an operator along, under each of its names" $ do
      [ "import Shapes ((<+>))", "main = 9 <+> 5 <+> 1" ] <> shapes `gives` "5"
      [ "import Shapes as S", "main = 9 S.<+> 5 S.<+> 1" ] <> shapes `gives` "5"
    it "is needed: names of other modules are not just there" $ do
      [ "main = Shapes.area" ] <> shapes `rejected` "t:1:8: error:\n  no module is imported as 'Shapes'"
      [ "import Shapes as S", "main = Shapes.area" ] <> shapes `rejected` "no module is imported as 'Shapes'"
      [ "import Shapes", "main = area" ] <> shapes `rejected` "variable not in scope: 'area'"
      [ "import Shapes", "f : Shape -> Int", "f _ = 1", "main = 1" ] <> shapes `rejected` "type not in scope: 'Shape'"
    it "is only for what is exported" $ do
      [ "import Shapes", "main = Shapes.hidden 1" ] <> shapes `rejected` "the module 'Shapes' exports no 'hidden'"
      [ "import Shapes (hidden)", "main = 1" ] <> shapes `rejected` "t:1:16: error:\n  the module 'Shapes' exports no 'hidden'"
      [ "import Shapes (Square)", "main = 1" ] <> shapes `rejected` "'Square' is a constructor; import it with its type: Shape(..)"
      [ "import Colors", "main = 1" ] `rejected` "there is no module 'Colors' (it would be in the file Colors.prim"
    it "can't hide, unless it is of the prelude, which can't have a list" $ do
      [ "import Shapes hiding (area)", "main = 1" ] <> shapes `rejected` "only the prelude's names can be hidden"
      [ "import Prelude (map)", "main = 1" ] `rejected` "all of the prelude is always imported"
    it "can't use a name for two modules" $ do
      [ "import Shapes as S", "import Other as S", "main = 1" ] <> shapes <> [ "module Other () where" ]
        `rejected` "t:2:1: error:\n  'S' already stands for the module 'Shapes'"
      [ "import Shapes as Prelude", "main = 1" ] <> shapes `rejected` "'Prelude' already stands"
      [ "import Shapes as S", "import Shapes (area)", "main = area (S.Square 1)" ] <> shapes `gives` "1"
    it "of a name that is there already makes it ambiguous" $ do
      let other = [ "module Other (area, map) where", "area = 1", "map = 2" ]
      [ "import Shapes as S (area)", "import Other (area)", "main = area" ] <> shapes <> other
        `rejected` "'area' is ambiguous: both 'Other' and 'Shapes' define it\n  leave it out of the import lists and write Other.area or S.area"
      [ "import Shapes (area)", "area = 1", "main = area" ] <> shapes
        `rejected` "both this program and 'Shapes' define it\n  leave it out of the import lists and write Shapes.area"
      [ "import Other (map)", "main = map" ] <> other
        `rejected` "both 'Other' and the prelude define it\n  to use that of 'Other', begin it with: import Prelude hiding (map)\n  to use the prelude's, write Prelude.map"
      [ "import Other (map)", "import Prelude hiding (map)", "main = map" ] <> other `gives` "2"
      [ "import Other (area, map)", "main = 5" ] <> other `gives` "5"

  describe "the prelude" $ do
    it "can always be written with its name, also what is hidden" $ do
      [ "import Prelude hiding (map)", "map x = x + 1", "main = Prelude.map map [1]" ] `gives` "[1,2,[0]]"
      [ "import Prelude hiding ((<>), Maybe(..))", "f : Prelude.Maybe a -> String", "f Prelude.Nothing = \"a\" Prelude.<> \"b\""
        , "f (Prelude.Just _) = \"c\"", "main = f Prelude.Nothing" ] `gives` "\"ab\""
      [ "main = Prelude.mapp" ] `rejected` "the prelude has no 'mapp'"
      [ "import Prelude as P hiding (map)", "main = P.length (P.map P.not [])" ] `gives` "0"
    it "can be reached where a local variable has the name, also what is built in" $ do
      [ "f ord div seq = Prelude.ord ord + 10 `Prelude.div` div + Prelude.seq seq 1", "main = f 'a' 5 0" ] `gives` "100"
      [ "import Prelude hiding (ord)", "ord = 2", "main = Prelude.ord 'a' + ord" ] `gives` "99"
    it "keeps its primitives to itself" $ do
      [ "main = primStrLen \"a\"" ] `rejected` "variable not in scope: 'primStrLen'"
      [ "main = Prelude.primStrLen \"a\"" ] `rejected` "the prelude has no 'primStrLen'"
      [ "primStrLen s = 7", "main = primStrLen \"a\" + stringLength \"b\"" ] `gives` "8"

    it "keeps what would show a token or make up a request to itself" $ do
      for_ [ "perform", "wireError", "taskId", "handleCodec", "resolverCodec", "endpointCodec", "endpointAnd", "llmReplyCodec", "promptCodec" ] $ \name -> do
        [ "main = " <> name ] `rejected` ("variable not in scope: '" <> name <> "'")
        [ "main = Prelude." <> name ] `rejected` ("the prelude has no '" <> name <> "'")
      for_ [ "Done", "Perform", "Fork", "Resolver", "Handle", "Task", "Op" ] $ \name -> do
        [ "main = " <> name ] `rejected` ("data constructor not in scope: '" <> name <> "'")
        [ "f x = case x of", "  Prelude." <> name <> " -> 1", "main = 1" ] `rejected` ("the prelude has no '" <> name <> "'")
      accepted [ "f : Resolver -> Handle i -> Task a -> Op r req res -> Eff r ()", "f _ _ _ _ = pure ()", "main = 1" ]
    it "leaves the names of its helpers to programs" $
      [ "digit = 1", "decodeAt = 2", "main = digit + decodeAt" ] `gives` "3"

  describe "the module Handlers" $ do
    let handled imports = imports <> [ "main : Resolver -> Eff r ()", "main _ = Handlers.handling [] (pure ())" ]
        clashes = "there is already a module 'Handlers', which comes with the compiler"
    it "is there for programs and modules that import it" $ do
      accepted (handled [ "import Handlers" ])
      handled [] `rejected` "no module is imported as 'Handlers'"
      [ "main = handling" ] `rejected` "variable not in scope: 'handling'"
      accepted [ "import A", "main = A.f", "module A (f) where", "import Handlers as H (Clause)", "f : [Clause r]", "f = []", "g = H.on" ]
      [ "on = 1", "main = on" ] `gives` "1"
    it "has private definitions, and gives no access to those of the prelude" $ do
      [ "import Handlers", "main = Handlers.handled" ] `rejected` "the module 'Handlers' exports no 'handled'"
      [ "import Handlers (Clause(..))", "main = 1" ] `rejected` "the module 'Handlers' exports no constructors of 'Clause'"
      [ "import Handlers", "main = perform" ] `rejected` "variable not in scope: 'perform'"
      [ "import Handlers", "main = Handlers.perform" ] `rejected` "the module 'Handlers' exports no 'perform'"
    it "can't be replaced by one of the program's, in the text or in a file" $ do
      let fake = [ "module Handlers (handling) where", "handling _ e = e" ]
      handled [ "import Handlers" ] <> fake `rejected` clashes
      [ "main = 1" ] <> fake `rejected` clashes
      [ ("p.prim", [ "", "import Handlers", "main = 1" ]), ("Handlers.prim", fake) ]
        `says` "p.prim:2:1: error:\n  the module 'Handlers' comes with the compiler, so the file d/Handlers.prim would not be used"
      [ ("p.prim", [ "import A", "main = 1" ]), ("A.prim", [ "module A () where", "import Handlers" ]), ("Handlers.prim", fake) ]
        `says` "d/A.prim:2:1: error:\n  the module 'Handlers' comes with the compiler"
    it "is not part of the program's text" $
      fst <$> joined [("p.prim", handled [ "import Handlers" ])] `shouldBe` Right (T.unlines (handled [ "import Handlers" ]))

  describe "a module" $ do
    it "is separate from others, which can define the same names" $
      [ "import A", "import B", "f = 1", "data T = C", "main = (f, A.f, B.f A.C)", "module A (f, T(..)) where", "f = 2", "data T = C | D"
        , "module B (f) where", "import A as X", "f x = case x of", "  X.C -> 3", "  X.D -> 4" ] `gives` "[0,1,2,3]"
    it "can keep the constructors of a type to itself" $ do
      [ "import Shapes", "main = Shapes.reveal (Shapes.secret 2)" ] <> shapes `gives` "200"
      [ "import Shapes", "main = Shapes.Secret 2" ] <> shapes `rejected` "exports no 'Secret'"
      [ "import Shapes", "f (Shapes.Secret n) = n", "main = 1" ] <> shapes `rejected` "exports no 'Secret'"
      [ "import Shapes (Secret(..))", "main = 1" ] <> shapes `rejected` "the module 'Shapes' exports no constructors of 'Secret'"
      [ "import Shapes (Secret)", "f : Secret -> Int", "f = Shapes.reveal", "main = 1" ] <> shapes `gives` "1"
    it "can only export what it defines, and constructors only with their type" $ do
      [ "main = 1", "module A (map) where" ] `rejected` "t:2:11: error:\n  this module doesn't define 'map'"
      [ "main = 1", "module A (C) where", "data T = C" ] `rejected` "'C' is a constructor; list its type"
    it "says so if it names something that is in the prelude, too" $
      [ "import A", "main = A.f", "module A (f) where", "map = 1", "f = map" ]
        `rejected` "both this module and the prelude define it\n  to use this module's, begin the module with: import Prelude hiding (map)"
    it "is there only once, and isn't the prelude" $ do
      [ "main = 1", "module A () where", "module A () where" ] `rejected` "t:3:1: error:\n  there is already a module 'A'"
      [ "main = 1", "module Prelude () where" ] `rejected` "there is already a module 'Prelude'"
      [ "main = 1", "module Main () where" ] `rejected` "there is already a module 'Main'"
    it "can't be part of a circle" $ do
      [ "import A", "main = 1", "module A () where", "import B", "module B () where", "import A" ]
        `rejected` "t:4:1: error:\n  modules can't import each other in a circle: A, B"
      [ "import Main", "main = 1" ] `rejected` "the module 'Main' imports itself"
    it "has type errors that tell its types from others" $
      [ "import A", "data T = C", "f : T -> Int", "f _ = 1", "main = f A.c", "module A (T, c) where", "data T = C", "c = C" ]
        `rejected` "expected: Main.T\n    actual:   A.T"
    it "can be the program itself" $ do
      [ "module Demo (main) where", "import A", "main = A.f", "module A (f) where", "f = 3" ] `gives` "3"
      void (compileProgram "t" "module Demo () where\nmain : Resolver -> Eff r ()\nmain _ = pure ()\n") `shouldBe` Right ()
      void (compileProgram "t" "module Demo () where\nmain = 1\n") `shouldSatisfy` either (T.isInfixOf "'main' must have the type") (const False)
    it "can have any name, also one that the compiler might want" $
      for_ [ "Probe", "Program" ] $ \name ->
        void (compileProgram "t" ("import " <> name <> "\nmain : Resolver -> Eff r ()\nmain _ = pure ()\nmodule " <> name <> " (probe) where\nprobe = 1\n"))
          `shouldBe` Right ()
    it "doesn't provide the program's main or resume" $
      void (compileProgram "t" "import A\nmodule A (main) where\nmain : Resolver -> Eff r ()\nmain _ = pure ()\n")
        `shouldSatisfy` either (T.isInfixOf "needs a definition of 'main") (const False)

  describe "the files of a program" $ do
    let uses n = [ "import " <> n, "x = " <> n <> ".y" ]
        has n  = [ "module " <> n <> " (y) where", "y = 1" ]
    it "are left alone if it is only one" $ do
      fst <$> joined [("p.prim", ["import Nowhere", "main = 1"])] `shouldBe` Right "import Nowhere\nmain = 1\n"
      runIdentity (joinProgram (\_ -> pure Nothing) "p" "main = 1") & map snd & (`shouldBe` Right "main = 1")
    it "are joined by name after the program, each once" $ do
      let files = [ ("p.prim", uses "B"), ("A.prim", has "A"), ("B.prim", ["module B (y) where", "import C", "import A", "y = A.y + C.y"])
                  , ("C.prim", ["module C (y) where", "import A", "y = A.y"]), ("Unused.prim", ["not even source"]) ]
      fst <$> joined files `shouldBe` Right (T.intercalate "\n" (map (T.unlines . snd) (take 4 files)))
      (joined files >>= snd) `shouldBe` Right ()
    it "are not looked at for a module that is in the text" $
      fst <$> joined [("p.prim", uses "A" <> has "A"), ("A.prim", ["nonsense"])] `shouldBe` Right (T.unlines (uses "A" <> has "A"))
    it "compile the same when they are joined" $
      accepted [ either identity fst (joined [("p.prim", uses "A"), ("A.prim", has "A")]) ]
    it "are named in errors, with their own lines" $ do
      let with' src = [ ("d/p.prim", uses "A" <> [ "", "", "", "" ]), ("A.prim", "module A (y) where" : src) ]
      with' [ "y = 1", "z = nope" ] `says` "d/A.prim:3:5: error:\n  variable not in scope: 'nope'"
      with' [ "y = 1", "y : Int", "y = 2" ] `says` "d/A.prim:4:1: error:\n  multiple definitions of 'y' (first at 2:1)"
      with' [ "y = 1 + 'c'" ] `says` "d/A.prim:2:"
      with' [ "y = case True of", "  True -> 1" ] `says` "d/A.prim:2:5: error:\n  non-exhaustive"
      with' [ "y = 1 == 2 == 3" ] `says` "d/A.prim:2:"
      with' [ "y = (" ] `says` "d/A.prim:3:1:"
      [ ("d/p.prim", uses "A" <> [ "z = nope" ]), ("A.prim", has "A") ] `says` "d/p.prim:3:5: error:"
    it "have to be the modules they are named after" $ do
      let why = "d/A.prim:1:1: error:\n  this file has to hold the module 'A' and nothing else"
      [ ("p.prim", uses "A"), ("A.prim", [ "y = 1" ]) ] `says` why
      [ ("p.prim", uses "A"), ("A.prim", has "B") ] `says` why
      [ ("p.prim", uses "A"), ("A.prim", has "A" <> has "B") ] `says` why

  describe "primordial" $ do
    it "checks the examples" $
      for_ [ "basics", "chat", "handlers", "modules", "swap" ] $ \name ->
        primordial [ "check", "examples/" <> name <> ".prim" ] >>= (`shouldBe` Right "ok")
    it "finds the file of a module by its exact name, whatever the file system thinks" $ do
      tmp  <- getTemporaryDirectory
      uuid <- nextRandom
      let dir = tmp </> ("primordial-names-" <> show uuid)
          write name = BS.writeFile (dir </> name) . encodeUtf8 . T.unlines
      (do createDirectory dir
          write "handlers.prim" [ "import Handlers", "main = 1" ]
          write "p.prim" [ "import Shapes", "main = 1" ]
          write "shapes.prim" [ "module Shapes () where" ]
          primordial [ "check", dir </> "handlers.prim" ] >>= (`shouldBe` Right "ok")
          r <- primordial [ "check", dir </> "p.prim" ]
          r `shouldSatisfy` either (T.isInfixOf "there is no module 'Shapes'") (const False))
        `finally` removePathForcibly dir
    it "runs the example, which has two files" $ do
      r <- primordial [ "run", "examples/modules.prim", "--bindings", "examples/bindings.swap.json" ]
      r `shouldBe` Right "3x3 and 2x5: 19"
    it "starts from the files again once one that is imported has been edited" $ do
      tmp  <- getTemporaryDirectory
      uuid <- nextRandom
      let dir     = tmp </> ("primordial-modules-" <> show uuid)
          write name = BS.writeFile (dir </> name) . encodeUtf8 . T.unlines
          start   = primordial [ "run", dir </> "p.prim", "--bindings", dir </> "b.json" ]
          version n = [ "module Step (step) where", "step = " <> n ]
      (do createDirectory dir
          write "b.json" [ "{ \"Out\": { \"interface\": \"console\" }, \"Compiler\": { \"interface\": \"compiler\", \"with\": \"own\" },"
                         , "  \"Self\": { \"interface\": \"self\", \"approve\": false, \"versions\": \"kept\" } }" ]
          write "Step.prim" (version "1")
          write "p.prim" selfChanging
          -- It changes a definition in the imported module, by compiling the joined text
          start >>= (`shouldBe` Right "1\n10")
          start >>= (`shouldBe` Right "10")
          write "Step.prim" (version "2")
          start >>= (`shouldBe` Right "2"))
        `finally` removePathForcibly dir

-- | Prints its step, and if that is 1 becomes a version where it is 10.
selfChanging :: [Text]
selfChanging =
  [ "import Step (step)"
  , "main : Resolver -> Eff {Console, Self, Compiler} ()"
  , "main res = do"
  , "  out <- resolve res console \"Out\""
  , "  self <- resolve res self \"Self\""
  , "  compiler <- resolve res compiler \"Compiler\""
  , "  case (out, (self, compiler)) of"
  , "    (Ok o, (Ok me, Ok c)) -> do"
  , "      consolePrint o (showInt step)"
  , "      if step == 1 then change o me c else pure ()"
  , "    _ -> pure ()"
  , "change : Handle Console -> Handle Self -> Handle Compiler -> Eff {Console, Self, Compiler} ()"
  , "change o me c = do"
  , "  source <- selfSource me"
  , "  let edit = \\l -> if l == \"step = 1\" then \"step = 10\" else l"
  , "  new <- compileSource c (intercalate \"\\n\" (map edit (splitLines (fromMaybe \"\" source))))"
  , "  case new of"
  , "    Err (CompileError e) -> consolePrint o e"
  , "    Ok artifact -> do"
  , "      SwapError e <- selfSwap me artifact WNull"
  , "      consolePrint o e"
  , "resume : Resolver -> Wire -> Eff {Console, Self, Compiler} ()"
  , "resume res _ = do"
  , "  self <- resolve res self \"Self\""
  , "  case self of"
  , "    Err _ -> pure ()"
  , "    Ok me -> do"
  , "      selfConfirm me"
  , "      main res" ]

-- | Run the executable that was built with the tests.
primordial :: [[Char]] -> IO (Either Text Text)
primordial args = do
  build <- takeDirectory . takeDirectory <$> getExecutablePath
  (code, out, err) <- readProcessWithExitCode (build </> "primordial" </> "primordial") args ""
  pure (if code == ExitSuccess then Right (T.strip (cs out)) else Left (T.strip (cs err)))
