{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}

module TotalityProofErasureStg
  ( Nat(..)
  , Vec(..)
  , plus
  , useTotal
  , usePartial
  , useTerm
  ) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(..))

data Nat = Zero | Succ Nat

plus :: Nat -> Nat -> Nat
plus Zero     m = m
plus (Succ k) m = Succ (plus k m)

data Vec (a :: Type) (n :: Nat) where
  VNil  :: Vec a Zero
  VCons :: a -> Vec a n -> Vec a (Succ n)

{-# NOINLINE plusZeroR #-}
{-# TOTAL plusZeroR #-}
plusZeroR :: foreach (n :: Nat) -> plus n Zero :~: n
plusZeroR Zero     = Refl
plusZeroR (Succ k) = case plusZeroR k of Refl -> Refl

{-# NOINLINE partialProof #-}
{-# PARTIAL partialProof #-}
partialProof :: foreach (n :: Nat) -> plus n Zero :~: n
partialProof Zero     = Refl
partialProof (Succ k) = partialProof (Succ k)

{-# NOINLINE termProof #-}
{-# TERMINATING termProof #-}
termProof :: foreach (n :: Nat) -> plus n Zero :~: n
termProof Zero     = Refl
termProof (Succ k) = termProof (Succ k)

-- Proven-total call MUST be erased from STG.
useTotal :: foreach (n :: Nat) -> Vec Int (plus n Zero) -> Vec Int n
useTotal n v = case plusZeroR n of Refl -> v

-- PARTIAL call MUST remain in STG.
usePartial :: foreach (n :: Nat) -> Vec Int (plus n Zero) -> Vec Int n
usePartial n v = case partialProof n of Refl -> v

-- TERMINATING-assumed call MUST remain in STG.
useTerm :: foreach (n :: Nat) -> Vec Int (plus n Zero) -> Vec Int n
useTerm n v = case termProof n of Refl -> v
