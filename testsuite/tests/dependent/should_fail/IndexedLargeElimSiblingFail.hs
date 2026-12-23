{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures #-}

-- The calls stay stuck. The term match looks at k first.
module IndexedLargeElimSiblingFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data KA (n :: Nat) where
  KZ :: KA Z
  KS :: KA (S Z)

data W (n :: Nat) where
  WP :: KA n -> KA n -> W n

-- The first field fixes n, so the two rows cover every value.
w :: forall (n :: Nat). W n -> Type
w (WP KZ KZ) = Int
w (WP KS KS) = Bool

-- The same, with the two inaccessible rows written out.
v :: forall (n :: Nat). W n -> Type
v (WP KZ KZ) = Int
v (WP KZ KS) = Bool
v (WP KS KZ) = Char
v (WP KS KS) = Double

rW :: forall (k :: KA Z). w (WP KZ k) :~: Int
rW = Refl

rV :: forall (k :: KA Z). v (WP k KZ) :~: Int
rV = Refl

-- The rows do not cover WP KS KS, so the table declines.
w1 :: forall (n :: Nat). W n -> Type
w1 (WP KZ KZ) = Int

rW1 :: w1 (WP KZ KZ) :~: Int
rW1 = Refl

data KB (n :: Nat) where
  KBZ :: KB Z

data WQ (n :: Nat) where
  MkWQ :: KA n -> KB n -> WQ n

q :: forall (n :: Nat). WQ n -> Type
q (MkWQ KZ KBZ) = Int

-- No row matches the call.
rQ :: forall (x :: KB (S Z)). q (MkWQ KS x) :~: Int
rQ = Refl
