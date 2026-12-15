{-# LANGUAGE NoImplicitPrelude #-}

module Primordial.Prelude
  ( module X
  , cs
  ) where

import Protolude as X

import Protolude.Conv ( StringConv
                      , Leniency( Lenient )
                      , strConv
                      )

cs :: StringConv a b => a -> b
cs = strConv Lenient
