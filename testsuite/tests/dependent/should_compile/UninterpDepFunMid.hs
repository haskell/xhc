{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}
{-# LANGUAGE TypeOperators #-}

module UninterpDepFunMid where

import Data.Type.Equality ((:~:) (Refl))
import Unsafe.Coerce (unsafeCoerce)
import UninterpDepFunProv

indexFromVecAxiom
  :: foreach (n :: Nat) -> foreach (v :: Vec n a) -> foreach (i :: Fin n)
  -> indexArray (fromVecArray n v) i :~: lookupVec v i
indexFromVecAxiom _ _ _ = unsafeCoerce Refl

tabulateRefl
  :: foreach (n :: Nat) -> foreach (f :: Fin n -> a)
  -> tabulateArray n f :~: tabulateArray n f
tabulateRefl _ _ = Refl
