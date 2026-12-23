{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeOperators #-}

-- Check that known-constructor retained cases fold in Core without UnivCo,
-- and that unlifted constructor fields (I# x#) do not panic in index folding.
module NativeKnownConRetainedFold
  ( Nat(..)
  , Vec(..)
  , Box(..)
  , foldedVec
  , foldedOpen
  , foldedProof
  , boxUnlifted
  ) where

import Data.Type.Equality ((:~:)(..))
import GHC.Exts (Int(..))

data Nat = Z | S Nat

data Vec a (n :: Nat) where
  VNil  :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

oneStep :: foreach (n :: Nat) -> a -> Vec a n -> Vec a n
oneStep Z     _ v           = v
oneStep (S _) x (VCons _ t) = VCons x t
{-# INLINE oneStep #-}

foldedVec :: Int -> Vec Int (S (S Z)) -> Vec Int (S (S Z))
foldedVec x v = oneStep (S (S Z)) x v

foldedOpen :: foreach (k :: Nat) -> Int -> Vec Int (S k) -> Vec Int (S k)
foldedOpen k x v = oneStep (S k) x v

stepEq :: foreach (n :: Nat) -> n :~: n
stepEq Z     = Refl
stepEq (S _) = Refl
{-# INLINE stepEq #-}

foldedProof :: S (S (S Z)) :~: S (S (S Z))
foldedProof = stepEq (S (S (S Z)))

data Box = MkBox Int

boxRefl :: foreach (b :: Box) -> b :~: b
boxRefl (MkBox _) = Refl
{-# INLINE boxRefl #-}

{-# NOINLINE boxUnlifted #-}
boxUnlifted :: Int -> Int
boxUnlifted n =
  let m = n + 1
  in case m of
       I# x# ->
         let b = MkBox (I# x#)
         in case boxRefl b of
              Refl -> I# x#
