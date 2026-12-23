{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}

-- Provider module for TotalityEraseProofCore.
module TotalityEraseProofCoreProv
  ( Nat (..)
  , plus
  , Vec (..)
  , plusZeroR
  , symZeroR
  , symEq
  ) where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z m = m
plus (S n) m = S (plus n m)

data Vec a (n :: Nat) where
  VNil :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

{-# TOTAL plusZeroR #-}
{-# NOINLINE plusZeroR #-}
plusZeroR :: foreach (n :: Nat) -> plus n Z :~: n
plusZeroR Z = Refl
plusZeroR (S k) = case plusZeroR k of Refl -> Refl

{-# TOTAL symZeroR #-}
{-# NOINLINE symZeroR #-}
symZeroR :: foreach (n :: Nat) -> (plus n Z :~: n) -> n :~: plus n Z
symZeroR _ Refl = Refl

{-# TOTAL symEq #-}
{-# NOINLINE symEq #-}
symEq :: (a :~: b) -> b :~: a
symEq Refl = Refl
