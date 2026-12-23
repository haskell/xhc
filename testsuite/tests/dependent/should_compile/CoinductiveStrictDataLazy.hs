{-# LANGUAGE DependentTypes, SizedTypes, StrictData #-}
module CoinductiveStrictDataLazy where

-- Explicit '~' keeps the recursive field lazy under StrictData.
{-# COINDUCTIVE Stream #-}
data Stream a = SCons a ~(Stream a)

-- Strict non-recursive field is allowed on a coinductive datatype.
{-# COINDUCTIVE StrictHeadStream #-}
data StrictHeadStream a = SHCons !a ~(StrictHeadStream a)
