{-# LANGUAGE DependentTypes #-}
module CoinductiveIfaceInductiveConsumeFail where

import CoinductiveIfaceProvider (Stream (..))

data Nat = Zero | Succ Nat

-- An imported coinductive datatype must still suppress inductive subterm edges.
{-# TOTAL countS #-}
countS :: Stream a -> Nat
countS (SCons _ xs) = Succ (countS xs)
