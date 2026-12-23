{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}

module NativePatSynSourceFail where

import Data.Type.Equality ((:~:)(..))
import NativePatSynSourceLib

fPartRec :: Nat -> Nat
fPartRec (Succ n) = S (fPartRec n)

gWeird :: Nat -> Nat
gWeird Weird = Weird
gWeird (S n) = n

gDivRec :: Nat -> Nat
gDivRec BadView = Z
gDivRec (S n)   = S (gDivRec n)

gBang :: Nat -> Nat
gBang x = BangSucc x

gNatBang :: Nat -> Nat
gNatBang (NatBang _) = Z
gNatBang Z           = S Z

gPolyBang :: Maybe a -> Nat
gPolyBang (PolyBang _) = Z
gPolyBang Nothing      = S Z

gStrict :: Nat -> SNat
gStrict x = StrictS x

gClsRec :: Nat -> Nat
gClsRec ClsZ  = Z
gClsRec (S n) = S (gClsRec n)

gOpaqueRec :: Nat -> Nat
gOpaqueRec OpaqueZero = Z
gOpaqueRec (S n)      = S (gOpaqueRec n)

badPart :: foreach (n :: Nat) -> fPartRec (S n) :~: S (fPartRec n)
badPart _ = Refl

badWeird :: gWeird Z :~: Z
badWeird = Refl

badDiv :: foreach (n :: Nat) -> gDivRec (S n) :~: S (gDivRec n)
badDiv _ = Refl

badBang :: foreach (n :: Nat) -> gBang n :~: S n
badBang _ = Refl

badNatBang :: foreach (n :: Nat) -> gNatBang (S n) :~: Z
badNatBang _ = Refl

badPolyBang :: forall a (x :: a). gPolyBang (Just x) :~: Z
badPolyBang = Refl

badStrict :: foreach (n :: Nat) -> gStrict n :~: SS n
badStrict _ = Refl

badCls :: foreach (n :: Nat) -> gClsRec (S n) :~: S (gClsRec n)
badCls _ = Refl

badOpaque :: foreach (n :: Nat) -> gOpaqueRec (S n) :~: S (gOpaqueRec n)
badOpaque _ = Refl
