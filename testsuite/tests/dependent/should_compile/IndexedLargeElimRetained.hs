{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- A large elimination over a constructor with a retained field and a
-- fixed index.
module IndexedLargeElimRetained where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data RK (n :: Nat) where
  RKZ :: RK Z
  RKS :: foreach (m :: Nat) -> RK (S m)

f :: forall (n :: Nat). RK n -> Type
f RKZ = Int
f (RKS _) = Bool

-- The result uses the retained field.
g :: forall (n :: Nat). RK n -> Type
g RKZ = Int
g (RKS m) = Proxy m

-- A retained field and a lazy field.
data RB (n :: Nat) where
  RBZ :: RB Z
  RBS :: foreach (m :: Nat) -> Bool -> RB (S m)

h :: forall (n :: Nat). RB n -> Type
h RBZ = Int
h (RBS _ True) = Bool
h (RBS _ False) = Char

-- A domain with a fixed index.
f2 :: RK (S Z) -> Type
f2 (RKS _) = Bool

-- A match on the value of the retained field.
f3 :: forall (n :: Nat). RK n -> Type
f3 RKZ = Int
f3 (RKS Z) = Bool
f3 (RKS (S _)) = Char

-- A catch-all row.
fc :: forall (n :: Nat). RK n -> Type
fc RKZ = Int
fc _ = Bool

-- The index fixes the retained field.
g2 :: RK (S Z) -> Type
g2 (RKS m) = Proxy m

-- The index excludes RKS.
fz :: RK Z -> Type
fz RKZ = Int

pc0 :: f RKZ :~: Int
pc0 = Refl

pc1 :: f (RKS Z) :~: Bool
pc1 = Refl

-- A retained field can be a rigid variable.
pcm :: forall (m :: Nat). f (RKS m) :~: Bool
pcm = Refl

pg :: forall (m :: Nat). g (RKS m) :~: Proxy m
pg = Refl

ph :: forall (m :: Nat). h (RBS m False) :~: Char
ph = Refl

pf2 :: f2 (RKS Z) :~: Bool
pf2 = Refl

pf3 :: forall (m :: Nat). f3 (RKS (S m)) :~: Char
pf3 = Refl

pfc :: forall (m :: Nat). fc (RKS m) :~: Bool
pfc = Refl

pfcZ :: fc RKZ :~: Int
pfcZ = Refl

pg2 :: g2 (RKS Z) :~: Proxy Z
pg2 = Refl

pfz :: fz RKZ :~: Int
pfz = Refl
