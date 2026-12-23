{-# LANGUAGE DependentTypes, SizedTypes #-}
module CoinductiveBoot where

import CoinductiveBootUse ()

{-# COINDUCTIVE Stream #-}
data Stream a = SCons a (Stream a)
