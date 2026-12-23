{-# LANGUAGE DependentTypes #-}

-- A TERMINATING pragma is an assertion, not a proof of totality.
module NativeTotalityTerminating where

data Nat = Zero | Succ Nat

{-# TERMINATING loopy #-}
loopy :: Nat -> Nat
loopy n = loopy n

useLoopy :: Nat -> Nat
useLoopy n = loopy n

-- The check could prove this one, but the pragma still counts.
{-# TERMINATING addT #-}
addT :: Nat -> Nat -> Nat
addT Zero     n = n
addT (Succ m) n = Succ (addT m n)

-- Control: the same function without the pragma.
add :: Nat -> Nat -> Nat
add Zero     n = n
add (Succ m) n = Succ (add m n)
