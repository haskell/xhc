{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeOperators #-}
module NativeOpenEvalBuildDepElem where

import Data.Type.Equality ((:~:) (Refl))

-- At -O2, dsExplicitList emits GHC.Internal.Base.build @(Vec n) where the
-- element type mentions the runtime TermVarTy n. OpenWhnf must skip the
-- literal build fast path when indexed evaluation needs resolve_ty on elem_ty.
data Nat = Z | S Nat

data Vec (n :: Nat) where
  VNil  :: Vec 'Z
  VCons :: Nat -> Vec n -> Vec ('S n)

data SomeVec where
  MkSomeVec :: foreach (n :: Nat) -> Vec n -> SomeVec

zeroVecList :: SomeVec -> [Vec 'Z]
zeroVecList (MkSomeVec n x) = case n of
  Z ->
    let xs :: [Vec n]
        xs = [x]
    in xs
  S _ -> []

checkZeroVecList :: zeroVecList (MkSomeVec Z VNil) :~: '[ 'VNil ]
checkZeroVecList = Refl
