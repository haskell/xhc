{-# LANGUAGE DependentTypes #-}
module CoinductiveRequiresSizedTypesFail where

{-# COINDUCTIVE Stream #-}
data Stream a = SCons a (Stream a)
