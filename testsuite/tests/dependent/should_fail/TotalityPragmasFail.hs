{-# LANGUAGE DependentTypes #-}
-- Check that TOTAL pragmas emit GHC-92844 errors (even without -Wnon-total)
-- on non-total bindings, bindings relying on TERMINATING, callers of PARTIAL
-- bindings, and bindings carrying both TOTAL and PARTIAL.
module TotalityPragmasFail where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Zero | Succ Nat

{-# TOTAL badRec #-}
badRec :: Nat -> Nat
badRec n = badRec n

{-# TOTAL badMissing #-}
badMissing :: Nat -> Nat
badMissing (Succ n) = n

{-# TERMINATING assumed #-}
assumed :: Nat -> Nat
assumed n = assumed n

{-# TOTAL callAssumed #-}
callAssumed :: Nat -> Nat
callAssumed n = assumed n

{-# TOTAL assumedDirect #-}
{-# TERMINATING assumedDirect #-}
assumedDirect :: Nat -> Nat
assumedDirect n = assumedDirect n

{-# PARTIAL intPartial #-}
intPartial :: Nat -> Nat
intPartial n = intPartial n

{-# TOTAL callPartial #-}
callPartial :: Nat -> Nat
callPartial n = intPartial n

{-# TOTAL bothPrags #-}
{-# PARTIAL bothPrags #-}
bothPrags :: Nat -> Nat
bothPrags n = n

-- This call selects the defined branch. The TOTAL check still rejects badMissing.
observeMissing :: foreach (n :: Nat) -> badMissing (Succ n) :~: n
observeMissing _ = Refl
