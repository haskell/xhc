{-# LANGUAGE DependentTypes #-}

-- Check that -Werror=terminating-pragmas reports GHC-92843 for transitive TERMINATING
-- assumptions (both exported and unexported-sanitized) and GHC-92842 when a
-- TERMINATING binding still has missing cases.
module TotalityTerminatingSafeFail where

import TotalityTerminatingSafeFailProv (Nat (..), loopy, wrapped)

useExported :: Nat -> Nat
useExported n = loopy n

useUnexported :: Nat -> Nat
useUnexported n = wrapped n

{-# TERMINATING partial #-}
partial :: Nat -> Nat
partial (S n) = partial n
