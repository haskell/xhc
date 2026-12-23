{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns, TypeFamilies #-}

-- Calls of large eliminations over constructors with a fixed index that
-- must not reduce.
module IndexedLargeElimGadtFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data KA (n :: Nat) where
  KZ :: KA Z
  KS :: KA (S Z)

fixed :: forall (n :: Nat). KA n -> Type
fixed KZ = Int
fixed KS = Bool

-- A rigid scrutinee stays stuck, also at a fixed index.
rigid :: forall (k :: KA (S Z)). fixed k :~: Bool
rigid = Refl

open :: forall (n :: Nat) (k :: KA n). fixed k :~: Int
open = Refl

-- The equations do not cover KS, so there is no table.
partial :: forall (n :: Nat). KA n -> Type
partial KZ = Int

pPartial :: partial KZ :~: Int
pPartial = Refl

-- An index that is a type family application.
type family F (n :: Nat) :: Nat where
  F Z = Z

data KF (n :: Nat) where
  KFZ :: KF (F Z)

fam :: forall (n :: Nat). KF n -> Type
fam KFZ = Int

pFam :: fam KFZ :~: Int
pFam = Refl

-- A rigid scrutinee with a fixed index stays stuck, also under a nested
-- pattern.
data V (n :: Nat) where
  VN :: V Z
  VC :: Bool -> V n -> V (S n)

nest :: forall (n :: Nat). V n -> Type
nest VN = Int
nest (VC _ VN) = Bool
nest (VC _ (VC _ _)) = Char

rigidV :: forall (w :: V (S Z)). nest w :~: Bool
rigidV = Refl

-- At a closed index, the givens of KGF mention a type family. The
-- certifier cannot decide them, so the whole table declines.
data KG (n :: Nat) where
  KGF :: KG (F Z)
  KGV :: KG n

famZ :: KG Z -> Type
famZ KGF = Int
famZ KGV = Bool

pFamZ1 :: famZ KGF :~: Int
pFamZ1 = Refl

pFamZ2 :: famZ KGV :~: Bool
pFamZ2 = Refl

-- The term call evaluates the strict field. So a call with a rigid field
-- stays stuck.
data KR (n :: Nat) where
  KRZ :: !Bool -> KR Z
  KRS :: Bool -> KR (S Z)

kr :: forall (n :: Nat). KR n -> Type
kr (KRZ _) = Int
kr (KRS _) = Bool

rigidStrict :: forall (b :: Bool). kr (KRZ b) :~: Int
rigidStrict = Refl
