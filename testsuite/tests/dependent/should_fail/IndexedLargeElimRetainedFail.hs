{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- The calls stay stuck. The term call matches a rigid argument.
module IndexedLargeElimRetainedFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data RK (n :: Nat) where
  RKZ :: RK Z
  RKS :: foreach (m :: Nat) -> RK (S m)

f :: forall (n :: Nat). RK n -> Type
f RKZ = Int
f (RKS _) = Bool

f3 :: forall (n :: Nat). RK n -> Type
f3 RKZ = Int
f3 (RKS Z) = Bool
f3 (RKS (S _)) = Char

-- No row matches RKZ.
fm :: forall (n :: Nat). RK n -> Type
fm (RKS _) = Bool

-- The index fixes the constructor, but the argument is rigid.
rK :: forall (k :: RK (S Z)). f k :~: Bool
rK = Refl

-- The match on the retained field looks at a rigid variable.
rF3 :: forall (m :: Nat). f3 (RKS m) :~: Bool
rF3 = Refl

rM :: fm RKZ :~: Int
rM = Refl

-- The catch-all row needs the constructor of the rigid argument.
fc :: forall (n :: Nat). RK n -> Type
fc RKZ = Int
fc _ = Bool

rC :: forall (k :: RK (S Z)). fc k :~: Bool
rC = Refl
