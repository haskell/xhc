{-# LANGUAGE CPP, DependentTypes, NoListTuplePuns #-}
module P (partial, first, second, Tagged, tag, untag, unusedOne, unusedTwo) where

import Base

-- The Core has the position of this function, for the message of a failed match.
partial :: Nat -> Nat
partial (S n) = n

-- The Core of this function has no position.
first :: Nat -> Nat
first n = S n

second :: Nat -> Nat
#if defined(EDIT)
second n = S (S n)
#else
second n = S n
#endif

-- Nothing fixes the type variable of 'Tagged' in the last two functions, so GHC makes up a
-- type with a number. The unfolding has the number. It must not depend on whether GHC
-- reuses 'unusedOne'.
data Tagged t = Tagged Nat

tag :: Nat -> Tagged t
tag n = Tagged n
{-# NOINLINE tag #-}

untag :: Tagged t -> Nat
untag (Tagged n) = n
{-# NOINLINE untag #-}

unusedOne :: Nat -> Nat
unusedOne n = untag (tag n)

unusedTwo :: Nat -> Nat
#if defined(EDIT)
unusedTwo n = untag (tag (S n))
#else
unusedTwo n = untag (tag n)
#endif
