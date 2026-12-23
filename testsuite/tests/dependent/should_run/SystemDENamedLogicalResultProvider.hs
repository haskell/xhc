{-# LANGUAGE DependentTypes, LogicalTypes #-}
module SystemDENamedLogicalResultProvider
  ( Nat(..)
  , Pair(..)
  , isZero
  , ignoreLogical
  , firstOfPair
  , copy(..)
  , copyPlain(..)
  , etaSucc(..)
  , stepNat(..)
  , pairPlain(..)
  , noinlineCopy(..)
  , withheldCopy
  , opaqueCopy(..)
  , recCopy(..)
  , partialCopy(..)
  , incompleteCopy(..)
  , indirectCopy(..)
  , ruleTarget(..)
  ) where

import GHC.TerminationMode (L)

data Nat = Zero | Succ Nat
data Pair = Pair Nat Nat

{-# NOINLINE isZero #-}
isZero :: Nat %L -> Bool
isZero n = case n of
  Zero -> True
  Succ _ -> False

{-# NOINLINE ignoreLogical #-}
ignoreLogical :: Nat %L -> Bool
ignoreLogical n = True

{-# NOINLINE firstOfPair #-}
firstOfPair :: Pair %L -> Bool
firstOfPair p = case p of
  Pair Zero _ -> True
  _ -> False

copy :: Nat %L -> Nat
copy n = Succ n

copyPlain :: Nat -> Nat
copyPlain n = Succ n

etaSucc :: Nat -> Nat
etaSucc = Succ

stepNat :: Nat %L -> Nat
stepNat n = case n of
  Zero -> Succ Zero
  Succ k -> k

pairPlain :: Nat -> Nat -> Pair
pairPlain a b = Pair a b

{-# NOINLINE noinlineCopy #-}
noinlineCopy :: Nat %L -> Nat
noinlineCopy n = Succ n

withheldCopy :: Nat %L -> Nat
withheldCopy n = Succ n

{-# OPAQUE opaqueCopy #-}
opaqueCopy :: Nat %L -> Nat
opaqueCopy n = Succ n

recCopy :: Nat -> Nat
recCopy n = case n of
  Zero -> Zero
  Succ k -> Succ (recCopy k)

partialCopy :: Nat %L -> Nat
partialCopy n = Succ (error "partial")

incompleteCopy :: Nat %L -> Nat
incompleteCopy n = case n of
  Succ k -> k

indirectCopy :: Nat %L -> Nat
indirectCopy n = noinlineCopy n

{-# NOINLINE ruleTarget #-}
ruleTarget :: Nat %L -> Nat
ruleTarget n = Succ n
