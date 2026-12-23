{-# LANGUAGE DependentTypes #-}
-- Per-binding TOTAL and PARTIAL pragmas under -Werror=non-total, and
-- TERMINATING accepted under -Werror=non-total now that -Wterminating-pragmas
-- is a standalone opt-in audit flag.
module TotalityPragmasOk where

data Nat = Zero | Succ Nat

{-# TOTAL add #-}
add :: Nat -> Nat -> Nat
add Zero     n = n
add (Succ m) n = Succ (add m n)

{-# PARTIAL loop #-}
loop :: Nat -> Nat
loop n = loop n

{-# TERMINATING approx #-}
approx :: Nat -> Nat
approx Zero     = Zero
approx (Succ n) = approx (Succ n)
