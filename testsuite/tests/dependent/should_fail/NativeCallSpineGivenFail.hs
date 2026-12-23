{-# LANGUAGE DependentTypes #-}

-- A Given about the call cmp x x does not refine the different call
-- cmp x y.
module NativeCallSpineGivenFail where

import Data.Type.Equality ((:~:) (Refl))

step :: (a -> a -> Ordering) -> Ordering -> Bool
step _ LT = False
step _ EQ = True
step _ GT = False

p :: forall a. foreach (cmp :: a -> a -> Ordering) -> foreach (x :: a)
  -> foreach (y :: a) -> cmp x x :~: EQ -> step cmp (cmp x y) :~: True
p cmp x y prf = case prf of Refl -> Refl
