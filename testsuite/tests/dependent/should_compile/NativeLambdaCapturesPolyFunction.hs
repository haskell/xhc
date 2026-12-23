{-# LANGUAGE DependentTypes #-}

-- A type-argument lambda captures a polymorphic retained function and the
-- type variable in its type. The synthesized family must replace the
-- captured function before it substitutes the type variable.
module NativeLambdaCapturesPolyFunction where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl), sym)
import GHC.Matchability (Matchability)

subst :: forall {k} {m :: Matchability}. forall (p :: k %m -> Type) ->
         forall {x :: k} {y :: k}. x :~: y -> p x -> p y
subst _ Refl px = px

step :: (a -> a -> Ordering) -> Ordering -> Bool
step _ LT = False
step _ EQ = True
step _ GT = False

p :: forall a. foreach (cmp :: a -> a -> Ordering) -> foreach (x :: a)
  -> cmp x x :~: EQ -> step cmp (cmp x x) :~: True
p cmp x prf = subst (\o -> step cmp o :~: True) (sym prf) Refl
