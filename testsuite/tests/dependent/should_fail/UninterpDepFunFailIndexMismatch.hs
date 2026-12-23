{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NoListTuplePuns #-}

module UninterpDepFunFailIndexMismatch where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Unsafe.Coerce (unsafeCoerce)

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data Array (n :: Nat) (a :: Type) = MkArray

{-# NOINLINE fromVecArray #-}
fromVecArray :: foreach (n :: Nat) -> Vec n a -> Array n a
fromVecArray _ _ = unsafeCoerce MkArray

-- Mismatched dependent index: v has kind Vec m Int, but fromVecArray n expects Vec n Int.
bad
  :: foreach (n :: Nat) -> foreach (m :: Nat) -> foreach (v :: Vec m Int)
  -> Proxy (fromVecArray n v)
bad _ _ _ = Proxy
