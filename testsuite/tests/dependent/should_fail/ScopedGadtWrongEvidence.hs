{-# LANGUAGE DependentTypes, GADTs #-}
module ScopedGadtWrongEvidence where

import NativeScopedRigidHeaderProvider

data Evidence a b where
  Evidence :: Convert a b => Evidence a b

wrong :: Evidence Bool Int -> Marked (7 :: Int)
wrong Evidence = alias @Bool @Int True
