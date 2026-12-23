{-# LANGUAGE GHC2024, DependentTypes, LinearTypes #-}
module DependentLinearForeachPprFail where

data Nat = Z | S Nat

-- Unannotated multiplicity variable m fails GHC-38026; stderr must print
-- `foreach (n %m :: Nat) ->` cleanly instead of `Nat %m -> ()`.
bad :: forall m. foreach (n %m :: Nat) -> Nat
bad n = n
