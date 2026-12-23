{-# LANGUAGE DependentTypes #-}
module NativeRetainedTypeDomain where

import Data.Kind (Type)

type Lifted = Type

type Quantified = foreach (a :: Type). a -> a

type QuantifiedAlias = foreach (a :: Lifted) -> a -> a
