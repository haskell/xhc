{-# LANGUAGE DataKinds, DependentTypes, ListTuplePuns, GADTs, KindSignatures,
             PolyKinds, ScopedTypeVariables, TypeOperators #-}
{-# OPTIONS_GHC -O1 -fenable-rewrite-rules #-}
module NativeOpenIndexedAppendRulesFail where

import Data.Type.Equality ((:~:)(Refl))
import qualified PackedVecLibrary as P

{-# RULES "untrusted-appendVec" forall (xs :: P.Vec a n). P.appendVec P.VNil xs = xs #-}

appendEmpty :: forall a (n :: P.Nat) (xs :: P.Vec a n).
               P.appendVec 'P.VNil xs :~: xs
appendEmpty = Refl
