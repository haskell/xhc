{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- After the expansion of a catch-all row, a call on a rigid scrutinee
-- stays stuck, also when its index is apart from an earlier row.
module IndexedLargeElimCatchAllStuck where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data KA (n :: Nat) where
  KZ :: KA Z
  KS :: KA (S Z)

g :: forall (n :: Nat). KA n -> Type
g KZ = Int
g _ = Bool

rigidG :: forall (k :: KA (S Z)). g k :~: Bool
rigidG = Refl

data V (n :: Nat) where
  VN :: V Z
  VC :: Bool -> V n -> V (S n)

f2 :: forall (n :: Nat). V n -> Type
f2 (VC _ VN) = Int
f2 (VC _ _) = Bool
f2 VN = Char

rigidF2 :: forall (w :: V (S Z)). f2 (VC True w) :~: Bool
rigidF2 = Refl

data Box a = MkBox a

fy :: forall (n :: Nat). Box (KA n) -> Type
fy (MkBox KZ) = Int
fy _ = Bool

rigidFy :: forall (b :: Box (KA (S Z))). fy b :~: Bool
rigidFy = Refl
