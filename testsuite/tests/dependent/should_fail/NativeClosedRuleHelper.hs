{-# LANGUAGE DependentTypes #-}
-- Helpers whose rules change their values.
module NativeClosedRuleHelper (h (..), hR (..), succN (..)) where

import NativeClosedRuleNat (Nat (..))

h :: Nat -> Nat
h n = n
{-# NOINLINE h #-}

{-# RULES "h/zero" forall n. h n = Zero #-}

hR :: Nat -> Nat
hR n = n
{-# NOINLINE hR #-}

succN :: Nat -> Nat
succN n = Succ n

{-# RULES "hR/two" forall n. hR n = Succ (Succ Zero) #-}
