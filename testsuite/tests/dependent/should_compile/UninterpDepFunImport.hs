{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}
{-# LANGUAGE TypeOperators #-}

module UninterpDepFunImport where

import Data.Type.Equality ((:~:) (Refl))
import UninterpDepFunProv
import UninterpDepFunMid

useIndexFromVec
  :: foreach (n :: Nat) -> foreach (v :: Vec n a) -> foreach (i :: Fin n)
  -> indexArray (fromVecArray n v) i :~: lookupVec v i
useIndexFromVec n v i = indexFromVecAxiom n v i

useTabulate
  :: foreach (n :: Nat) -> foreach (f :: Fin n -> a)
  -> tabulateArray n f :~: tabulateArray n f
useTabulate n f = tabulateRefl n f

useReplicate
  :: foreach (n :: Nat) -> foreach (x :: a)
  -> replicateArray n x :~: replicateArray n x
useReplicate _ _ = Refl

useSameMod
  :: foreach (n :: Nat) -> foreach (x :: a)
  -> sameModArray n x :~: sameModArray n x
useSameMod n x = sameModRefl n x
