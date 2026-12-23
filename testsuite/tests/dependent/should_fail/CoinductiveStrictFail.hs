{-# LANGUAGE DependentTypes, SizedTypes #-}
module CoinductiveStrictFail where

{-# COINDUCTIVE StrictStream #-}
data StrictStream a = SCons a !(StrictStream a)

{-# COINDUCTIVE EvenBad #-}
{-# COINDUCTIVE OddBad #-}
data EvenBad a = ECons a !(OddBad a)
data OddBad  a = OCons a (EvenBad a)
