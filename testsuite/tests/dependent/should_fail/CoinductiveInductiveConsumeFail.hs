{-# LANGUAGE DependentTypes, SizedTypes #-}
module CoinductiveInductiveConsumeFail where

import Data.Void (Void)

data Nat = Zero | Succ Nat

{-# COINDUCTIVE Stream #-}
data Stream a = SCons a (Stream a)

-- Pattern matching a coinductive datatype must not emit inductive subterm edges.
{-# TOTAL countS #-}
countS :: Stream a -> Nat
countS (SCons _ xs) = Succ (countS xs)

-- Higher-order coinductive fields must not emit inductive subterm edges (Agda #1946).
{-# COINDUCTIVE U #-}
data U = MkU (Nat -> U)

{-# TOTAL empty #-}
empty :: U -> Void
empty (MkU f) = empty (f Zero)
