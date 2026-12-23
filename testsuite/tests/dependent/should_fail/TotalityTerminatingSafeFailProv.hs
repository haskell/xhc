{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-terminating-pragmas #-}

-- Provider for TotalityTerminatingSafeFail: exports one TERMINATING function
-- and one wrapper around an unexported TERMINATING helper.
module TotalityTerminatingSafeFailProv (Nat (..), loopy, wrapped) where

data Nat = Z | S Nat

{-# TERMINATING loopy #-}
loopy :: Nat -> Nat
loopy n = loopy n

{-# TERMINATING secret #-}
secret :: Nat -> Nat
secret n = secret n

wrapped :: Nat -> Nat
wrapped n = secret n
