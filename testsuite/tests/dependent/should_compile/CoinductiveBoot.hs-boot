{-# LANGUAGE DependentTypes, SizedTypes #-}
module CoinductiveBoot where

import Data.Kind (Type)

{-# COINDUCTIVE Stream #-}
data Stream (a :: Type)
