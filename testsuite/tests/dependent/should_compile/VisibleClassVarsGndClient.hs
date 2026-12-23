{-# LANGUAGE DerivingStrategies, DerivingVia, FlexibleInstances, GeneralizedNewtypeDeriving, MultiParamTypeClasses #-}
module VisibleClassVarsGndClient
  ( PlainInt (..)
  , PlainVia (..)
  , PlainMix (..)
  ) where

import VisibleClassVariablesProvider (Bits (..), Mix (..))

newtype PlainInt = MkPlainInt Int
  deriving newtype (Bits)

newtype PlainVia = MkPlainVia Bool
  deriving Bits via Bool

newtype PlainMix = MkPlainMix Char
  deriving (Mix Int Bool) via Char
