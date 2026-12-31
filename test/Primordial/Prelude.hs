{-# LANGUAGE NoImplicitPrelude #-}

module Primordial.Prelude
  ( module X
  , cs
  ) where

-- The kind 'Type' is hidden: the compiler's own syntax trees use that name
-- constantly. Import Data.Kind (Type) where the kind is really needed.
import Protolude as X hiding ( Type )

import Data.Generics.Labels ()  -- orphan IsLabel instance for #field lenses
import Protolude.Conv       ( StringConv
                            , Leniency( Lenient )
                            , strConv
                            )

cs :: StringConv a b => a -> b
cs = strConv Lenient
