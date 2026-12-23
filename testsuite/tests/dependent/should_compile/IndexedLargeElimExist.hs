{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- A large elimination over constructors with existential type variables,
-- with nested patterns.
module IndexedLargeElimExist where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data V (n :: Nat) where
  VN :: V Z
  VC :: Bool -> V n -> V (S n)

big :: forall (n :: Nat). V n -> Type
big VN = Int
big (VC _ _) = Bool

pVN :: big VN :~: Int
pVN = Refl

pVC :: big (VC True VN) :~: Bool
pVC = Refl

-- The right-hand side uses a field whose type mentions an existential.
field :: forall (n :: Nat). V n -> Type
field VN = Proxy VN
field (VC _ v) = Proxy v

pField :: field (VC True VN) :~: Proxy VN
pField = Refl

-- Nested patterns fix the existential of the outer constructor.
nest :: forall (n :: Nat). V n -> Type
nest VN = Int
nest (VC _ VN) = Bool
nest (VC _ (VC _ _)) = Char

pN1 :: nest (VC True VN) :~: Bool
pN1 = Refl

pN2 :: nest (VC True (VC False VN)) :~: Char
pN2 = Refl
