{-# LANGUAGE DependentTypes, SizedTypes, TypeFamilies #-}
module CoinductiveNegPosFail where

{-# COINDUCTIVE BadCo #-}
data BadCo = MkBadCo (BadCo -> ())

type family Hide where
  Hide = BadFam

{-# COINDUCTIVE BadFam #-}
data BadFam = MkBadFam (Hide -> ())
