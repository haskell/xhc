{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, ListTuplePuns,
             GADTs, KindSignatures, PolyKinds, TypeOperators #-}
module NativeOpenIndexedAppendNoRules where

import Data.Type.Equality ((:~:)(Refl))
import qualified PackedVecLibrary as P

appendEmpty :: forall a (n :: P.Nat) (xs :: P.Vec a n).
               P.appendVec 'P.VNil xs :~: xs
appendEmpty = Refl

appendStep :: forall a (m :: P.Nat) (n :: P.Nat)
                     (x :: a) (xs :: P.Vec a m) (ys :: P.Vec a n).
              P.appendVec ('P.VCons x xs) ys :~: 'P.VCons x (P.appendVec xs ys)
appendStep = Refl
