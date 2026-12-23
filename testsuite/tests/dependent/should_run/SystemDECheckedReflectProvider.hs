{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, LogicalTypes, GADTs #-}
{-# LANGUAGE ScopedTypeVariables, TypeFamilies, TypeOperators #-}
module SystemDECheckedReflectProvider
  ( Nat(..), Plus, Vec(..), first, step, fromMatch, composed, liftApplication
  , projectedArgument, projectedHead
  , shared, retainedExample, retainedDemand, programRefl, reflectEq
  , HeaderAt(..), ReverseHeaderAt(..), checkedFrame, checkedReverseFrame
  ) where

import qualified Data.Type.Equality as Equality
import GHC.TerminationMode (L, P, reflectEq)

data Nat = Z | S Nat

{-# NOINLINE shared #-}
shared :: forall a b. (a Equality.:~: b) -> a -> b
shared proof value = case proof of
  Equality.Refl -> reflectEq
    (let forward = (Equality.Refl :: a Equality.:~: b)
         back = Equality.sym forward
     in Equality.trans (Equality.trans forward back) forward) value

type family Plus (n :: Nat) (m :: Nat) :: Nat where
  Plus 'Z m = m
  Plus ('S n) m = 'S (Plus n m)

data Vec (n :: Nat) a where
  VNil :: Vec 'Z a
  (:>) :: a -> Vec n a -> Vec ('S n) a

first :: Vec ('S n) a -> a
first (x :> _) = x

{-# INLINE step #-}
step :: forall n a. Vec ('S (Plus n 'Z)) a -> Vec (Plus ('S n) 'Z) a
step xs = reflectEq (Equality.Refl :: Plus ('S n) 'Z Equality.:~: 'S (Plus n 'Z)) xs

{-# NOINLINE fromMatch #-}
fromMatch :: forall n a. (Plus n 'Z Equality.:~: n) -> Vec n a -> Vec (Plus n 'Z) a
fromMatch proof xs = case proof of
  Equality.Refl ->
    reflectEq (Equality.Refl :: Plus n 'Z Equality.:~: n)
      (reflectEq (Equality.Refl :: n Equality.:~: Plus n 'Z) xs)

{-# NOINLINE composed #-}
composed :: forall a b c. (a Equality.:~: b) -> (b Equality.:~: c) -> a -> c
composed ab bc x = case ab of
  Equality.Refl -> case bc of
    Equality.Refl -> reflectEq
      (Equality.trans (Equality.sym (Equality.Refl :: b Equality.:~: a))
                      (Equality.Refl :: b Equality.:~: c)) x

{-# NOINLINE liftApplication #-}
liftApplication :: forall f g a b. (f Equality.:~: g) -> (a Equality.:~: b) -> f a -> g b
liftApplication fg ab xs = case fg of
  Equality.Refl -> case ab of
    Equality.Refl -> reflectEq
      (Equality.apply (Equality.Refl :: f Equality.:~: g)
                      (Equality.Refl :: a Equality.:~: b)) xs

rightZero :: foreach (n %L :: Nat) -> Plus n 'Z Equality.:~: n
rightZero Z = Equality.Refl
rightZero (S k) = case rightZero k of Equality.Refl -> Equality.Refl

-- The nominal family conversion can mention the retained variable.
retainedStep :: forall a. foreach (n %L :: Nat)
             -> Vec ('S (Plus n 'Z)) a -> Vec (Plus ('S n) 'Z) a
retainedStep n xs = reflectEq (Equality.Refl :: Plus ('S n) 'Z Equality.:~: 'S (Plus n 'Z)) xs

-- The match must still evaluate the boxed witness to obtain its nominal Given.
{-# NOINLINE retainedMatch #-}
retainedMatch :: forall a. foreach (n %L :: Nat)
              -> (Plus n 'Z Equality.:~: n) -> Vec n a -> Vec (Plus n 'Z) a
retainedMatch n proof xs = case proof of
  Equality.Refl -> reflectEq (Equality.Refl :: Plus n 'Z Equality.:~: n) xs

retainedExample :: Int
retainedExample = first (retainedStep Z (retainedMatch (S Z) (rightZero (S Z)) (42 :> VNil)))

retainedDemand :: Vec ('S 'Z) Int
retainedDemand = retainedMatch (S Z) (error "retained proof") (42 :> VNil)

{-# NOINLINE programRefl #-}
programRefl :: foreach (n %P :: Nat) -> Int -> Int
programRefl n value = reflectEq (Equality.Refl :: n Equality.:~: n) value

data HeaderAt (seen :: Bool) where
  Frame :: foreach (tag :: Bool) -> (seen ~ 'False) => HeaderAt seen

data ReverseHeaderAt (seen :: Bool) where
  ReverseFrame :: foreach (tag :: Bool) -> ('False ~ seen) => ReverseHeaderAt seen

-- Both constructor matches supply the same primitive equality.
{-# NOINLINE checkedFrame #-}
checkedFrame :: forall seen. HeaderAt seen -> HeaderAt seen -> Int
checkedFrame firstHeader secondHeader = case firstHeader of
  Frame _ -> case secondHeader of
    Frame _ -> reflectEq
      (Equality.Refl :: ('Frame True :: HeaderAt seen) Equality.:~: ('Frame True :: HeaderAt seen))
      47

{-# NOINLINE checkedReverseFrame #-}
checkedReverseFrame :: forall seen. ReverseHeaderAt seen -> Int
checkedReverseFrame (ReverseFrame _) = reflectEq
  (Equality.Refl :: ('Frame True :: HeaderAt seen) Equality.:~: ('Frame True :: HeaderAt seen))
  48

{-# NOINLINE projectedArgument #-}
projectedArgument :: forall f g a b. (f a Equality.:~: g b) -> a -> b
projectedArgument eq x = case eq of
  Equality.Refl -> reflectEq (Equality.inner (Equality.Refl :: f a Equality.:~: g b)) x

{-# NOINLINE projectedHead #-}
projectedHead :: forall f g a b c. (f a Equality.:~: g b) -> f c -> g c
projectedHead eq xs = case eq of
  Equality.Refl -> reflectEq (Equality.outer (Equality.Refl :: f a Equality.:~: g b)) xs
