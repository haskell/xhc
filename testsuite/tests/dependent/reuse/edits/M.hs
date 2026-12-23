{-# LANGUAGE CPP, DependentTypes, NoListTuplePuns #-}
#if defined(EXPORTS)
module M (Step(..), Two, step, two, self, viaMethod, viaSynonym, viaImported, aboutBase, count, down, up, alone) where
#else
module M where
#endif

import Data.Type.Equality ((:~:)(Refl))
import Base

class Step a where
  next :: a -> a

instance Step Nat where
  next n = step n

step :: Nat -> Nat
#if defined(METHOD)
step n = S (S n)
#else
step n = S n
#endif

two :: Nat
#if defined(SYNONYM)
two = S Z
#else
two = S (S Z)
#endif

type Two = two

#if defined(MOVED)
-- The functions below move, and nothing else changes.


alone :: Nat -> Nat
alone n = plus n (S Z)
#endif

-- The argument of 'self' moves into the type, so the solver must evaluate 'next Z' with
-- the instance above. The source does not name 'step'.
self :: foreach (n :: Nat) -> n :~: n
self n = Refl

viaMethod :: S Z :~: S Z
viaMethod = self (next Z)

-- A proof about a synonym. The source does not name 'two'.
viaSynonym :: Two :~: S (S Z)
viaSynonym = Refl

-- Only the body uses the proof of the other module. The interface of this module says
-- which rules the proof depends on.
viaImported :: Nat
viaImported = case grown of Refl -> Z

-- A proof about a function of the other module. The source of this module does not change
-- if 'bump' changes. Only the check of the old interface sees it.
aboutBase :: bump Z :~: S Z
aboutBase = Refl

-- Two total functions that call each other.
{-# TOTAL down #-}
down :: Nat -> Nat
down Z     = Z
down (S n) = up n

up :: Nat -> Nat
#if defined(LOOP)
up n = down (S n)
#else
up n = down n
#endif

#if defined(EDIT)
count :: Nat -> Nat
count n = plus n (S (S Z))
#else
count :: Nat -> Nat
count n = plus n (S Z)
#endif

#if !defined(MOVED)
alone :: Nat -> Nat
alone n = plus n (S Z)
#endif

#if defined(ADDED)
added :: Nat -> Nat
added n = count (alone n)
#endif
