{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures #-}

-- Two fields that share an index. A constructor in the first field fixes
-- the index of the second field. Each call reduces.
module IndexedLargeElimSibling where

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

pW1 :: w (WP KZ KZ) :~: Int
pW1 = Refl

pW2 :: w (WP KS KS) :~: Bool
pW2 = Refl

pV1 :: v (WP KZ KZ) :~: Int
pV1 = Refl

pV2 :: v (WP KS KS) :~: Double
pV2 = Refl

data KB (n :: Nat) where
  KBZ :: KB Z

data WQ (n :: Nat) where
  MkWQ :: KA n -> KB n -> WQ n

-- After KS, the second field has type KB (S Z). No constructor of KB
-- matches it, so the single row covers every value.
q :: forall (n :: Nat). WQ n -> Type
q (MkWQ KZ KBZ) = Int

pQ :: q (MkWQ KZ KBZ) :~: Int
pQ = Refl
