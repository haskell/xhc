{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NoListTuplePuns #-}

module UninterpDepFunFailKind where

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

-- Wrong kind for the foreach (n :: Nat) argument.
bad :: foreach (v :: Vec Z Int) -> Proxy (fromVecArray True v)
bad _ = Proxy
