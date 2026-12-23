{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}

-- Another module reduces the tables of RetainedTeleProofTableLib.
module RetainedTeleProofTable where

import Data.Type.Equality ((:~:) (Refl))
import RetainedTeleProofTableLib

sizeConCase :: forall (b :: Tm STy).
               sizeTm (Con OAll (ACons (Under (Here b)) ANil))
                 :~: S (plus (sizeTm b) Z)
sizeConCase = Refl

isVarVar :: forall (s :: Sort) (x :: Nat). isVar (Var s x) :~: True
isVarVar = Refl

isVarCon :: forall (b :: Tm STy).
            isVar (Con OAll (ACons (Under (Here b)) ANil)) :~: False
isVarCon = Refl

isLeafDefLeaf :: isLeafDef LeafDef :~: True
isLeafDefLeaf = Refl

isLeafDefCon :: forall (o :: Op) (n :: Nat).
                isLeafDef (ConDef o n) :~: False
isLeafDefCon = Refl

mkBoxConRefl :: forall (o :: Op) (n :: Nat).
                mkBoxCon o n :~: BoxCon o n
mkBoxConRefl = Refl

unBoxConRefl :: forall (o :: Op) (n :: Nat).
                unBoxCon (BoxCon o n) :~: n
unBoxConRefl = Refl

roundTripBox :: forall (o :: Op) (n :: Nat).
                unBoxCon (mkBoxCon o n) :~: n
roundTripBox = Refl
