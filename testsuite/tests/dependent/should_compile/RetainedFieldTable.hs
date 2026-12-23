{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}

-- Another module reduces the tables of RetainedFieldTableLib.
module RetainedFieldTable where

import Data.Type.Equality ((:~:) (Refl))
import RetainedFieldTableLib

stepR :: forall (n :: Nat) (k :: Nat) (t :: R n). sizeR (RNode k t) :~: S (sizeR t)
stepR = Refl

pickZero :: forall (n :: Nat) (t :: R n). pickR (RNode Z t) :~: S Z
pickZero = Refl

pickSucc :: forall (n :: Nat) (k :: Nat) (t :: R n). pickR (RNode (S k) t) :~: plus k (pickR t)
pickSucc = Refl

sizeFNode :: forall (n :: Nat) (g :: Nat -> Nat) (t :: F n). sizeF (FNode g t) :~: S (sizeF t)
sizeFNode = Refl

applyFNode :: forall (n :: Nat) (g :: Nat -> Nat) (t :: F n). applyF (FNode g t) :~: g Z
applyFNode = Refl

sizeGNode :: forall (n :: Nat) (g :: Nat -> Nat) (v :: V (g Z)). sizeG (GNode g v :: G n) :~: S Z
sizeGNode = Refl

sizeRUNode :: forall (k :: Nat) (t :: RU). sizeRU (RUNode k t) :~: S (sizeRU t)
sizeRUNode = Refl

sizeRDNode :: forall (k :: Nat) (v :: V k). sizeRD (RDNode k v) :~: S k
sizeRDNode = Refl

sizePNode :: forall (a :: Nat) (b :: Nat) (x :: V a) (y :: V b) (t :: P Z).
             sizeP (PNode a b x y t) :~: plus a (sizeP t)
sizePNode = Refl

sizeWNode :: forall (m :: Nat) (k :: Nat) (v :: V k). sizeW (WNode m k v) :~: plus m k
sizeWNode = Refl

isLeafQNode :: forall (k :: Nat) (t :: Q Z). isLeafQ (QNode k t) :~: False
isLeafQNode = Refl

sizeCon :: forall (n :: Nat) (k :: Nat) (as :: Args (arity k) n). sizeTm (Con k as) :~: S (sizeArgs as)
sizeCon = Refl

shiftCon :: forall (n :: Nat) (k :: Nat) (as :: Args (arity k) n). shiftTm (Con k as) :~: Con k (shiftArgs as)
shiftCon = Refl

isVarCon :: forall (n :: Nat) (k :: Nat) (as :: Args (arity k) n). isVar (Con k as) :~: False
isVarCon = Refl
