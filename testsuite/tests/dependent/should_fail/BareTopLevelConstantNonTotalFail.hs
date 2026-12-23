{-# LANGUAGE DependentTypes #-}
module BareTopLevelConstantNonTotalFail where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

loop :: Nat
loop = loop

bad :: loop :~: Z
bad = Refl
