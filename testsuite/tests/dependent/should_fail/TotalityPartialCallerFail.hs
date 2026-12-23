{-# LANGUAGE DependentTypes #-}
-- PARTIAL suppresses -Wnon-total-bindings on the binding itself, while
-- callers without PARTIAL still fail -Werror=non-total.
module TotalityPartialCallerFail where

data Nat = Zero | Succ Nat

{-# PARTIAL spin #-}
spin :: Nat -> Nat
spin n = spin n

caller :: Nat -> Nat
caller n = spin n
