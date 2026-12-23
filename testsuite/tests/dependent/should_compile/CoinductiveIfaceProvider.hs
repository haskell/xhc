{-# LANGUAGE DependentTypes, SizedTypes #-}
{-# OPTIONS_GHC -fwrite-totality #-}
module CoinductiveIfaceProvider where

{-# COINDUCTIVE Stream #-}
data Stream a = SCons a (Stream a)

{-# TOTAL shead #-}
shead :: Stream a -> a
shead (SCons x _) = x
