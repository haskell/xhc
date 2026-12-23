{-# LANGUAGE DependentTypes #-}
-- Check that the deprecated -Wtotality group emits a deprecation warning
-- while still warning on non-total bindings.
module TotalityDeprecatedFlag where

data Nat = Zero | Succ Nat

loop :: Nat -> Nat
loop n = loop n
