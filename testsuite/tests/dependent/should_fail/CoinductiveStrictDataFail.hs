{-# LANGUAGE DependentTypes, SizedTypes, StrictData #-}
module CoinductiveStrictDataFail where

-- StrictData makes the recursive field strict unless marked with '~'.
{-# COINDUCTIVE StrictDataStream #-}
data StrictDataStream a = SCons a (StrictDataStream a)
