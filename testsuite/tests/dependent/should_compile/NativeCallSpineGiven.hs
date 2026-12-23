{-# LANGUAGE DependentTypes #-}

-- A match on Refl gives the Given EQ ~ cmp x x about a call of a retained
-- function. The Given refines the argument cmp x x of step, so the
-- application step cmp (cmp x x) reduces to True.
module NativeCallSpineGiven where

import Data.Type.Equality ((:~:) (Refl))

step :: (a -> a -> Ordering) -> Ordering -> Bool
step _ LT = False
step _ EQ = True
step _ GT = False

p :: forall a. foreach (cmp :: a -> a -> Ordering) -> foreach (x :: a)
  -> cmp x x :~: EQ -> step cmp (cmp x x) :~: True
p cmp x prf = case prf of Refl -> Refl

-- The proof can go from the call through a retained variable.
q :: forall a. foreach (cmp :: a -> a -> Ordering) -> foreach (x :: a)
  -> foreach (o :: Ordering) -> cmp x x :~: o -> o :~: EQ
  -> step cmp (cmp x x) :~: True
q cmp x o p1 p2 = case p1 of Refl -> case p2 of Refl -> Refl

-- A call inside a constructor still matches by structure.
r :: forall a. foreach (cmp :: a -> a -> Ordering) -> foreach (x :: a)
  -> foreach (y :: a) -> foreach (z :: a) -> foreach (m :: Maybe Ordering)
  -> y :~: z -> m :~: Just (cmp x y) -> m :~: Just (cmp x z)
r _ _ _ _ _ p1 p2 = case p1 of Refl -> case p2 of Refl -> Refl
