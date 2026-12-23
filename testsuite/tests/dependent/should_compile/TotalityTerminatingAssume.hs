{-# LANGUAGE DependentTypes #-}

-- Check that callers of exported and unexported-wrapped TERMINATING functions
-- pass -Werror=non-total-bindings -Werror=non-positive-datatypes.
module TotalityTerminatingAssume where

import TotalityTerminatingAssumeProv (Nat (..), loopy, wrapped)

useExported :: Nat -> Nat
useExported n = loopy n

useUnexported :: Nat -> Nat
useUnexported n = wrapped n
