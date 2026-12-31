{-# OPTIONS_GHC -freduction-depth=400 #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications  #-}

-- | The printer in the language itself (@compiler/Pretty.prim@): compared with the one of the Haskell compiler, and with what the parser
-- makes of its output.
module Primordial.SelfHosted.PrettySpec
  ( prop_selfHostedPretty
  , spec_selfHostedPretty
  ) where

import Primordial.Prelude

import Control.Lens              ( over )
import Data.Generics.Product     ( types )
import Test.Hspec                ( Expectation
                                 , Spec
                                 , describe
                                 , it
                                 , shouldBe
                                 )
import Test.QuickCheck           ( Property
                                 , counterexample
                                 , forAll
                                 , (===)
                                 )

import qualified Data.Char as C
import qualified Data.Text as T

import Primordial.Compile        ( parseWithPrelude )
import Primordial.Own            ( Prelude'(..)
                                 , syntaxWith
                                 )
import Primordial.SelfHosted.Run ( allSources
                                 , ourPrograms
                                 )
import Primordial.Syntax         ( fixProgram
                                 , parseFlatModules
                                 )
import Primordial.Syntax.AST     ( Literal(..) )
import Primordial.Syntax.Fixity  ( defaultFixities )
import Primordial.Syntax.Gen     ( genModules )
import Primordial.Syntax.Helpers ( treeAs )
import Primordial.Syntax.Pretty  ( renderModules )

-- | Printing any modules gives what the Haskell compiler prints, and parsing that gives the same tree.
prop_selfHostedPretty :: Property
prop_selfHostedPretty = forAll (map (over (types @Literal) plain) <$> genModules) $ \ms ->
  let src      = renderModules ms
      expected = parseFlatModules "t" src >>= traverse (fixProgram defaultFixities)
  in counterexample (cs src) $ syntaxWith None "t" src === first show (map renderModules expected)
  where
    -- Which characters after ASCII can't be seen, and get printed as numbers, is something that only the Haskell compiler knows.
    plain l = case l of
      LChar c   -> LChar (visible c)
      LString t -> LString (T.map visible t)
      LInt i    -> LInt i
    visible c = if C.isAscii c || C.isPrint c then c else 'x'

spec_selfHostedPretty :: Spec
spec_selfHostedPretty = describe "the printer in the language itself" $ do
  it "prints all of our programs like the Haskell compiler" $ do
    programs <- ourPrograms
    for_ programs $ \src -> first (const ()) (syntaxWith Usual "t" src) `shouldBe` bimap (const ()) renderModules (parseWithPrelude "t" src)
  it "prints what is parsed as the same tree" $
    allSources >>= traverse_ sameTree

sameTree :: Text -> Expectation
sameTree src = (syntaxWith None "t" src >>= treeAs) `shouldBe` treeAs src
