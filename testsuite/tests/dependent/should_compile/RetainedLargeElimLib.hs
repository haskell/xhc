{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}

-- A large elimination can match a constructor with a retained (foreach)
-- field. A later field type can mention the retained field. Each
-- elimination gets a source table. Its uses in types reduce in this module
-- and in RetainedLargeElim.
module RetainedLargeElimLib
  ( Nat (..), Vec (..)
  , R (..), big (..), bigN (..)
  , D (..), bigD (..), bigDV (..), bigDW (..), WrapD (..), bigWD (..)
  , RU (..), bigRU (..), depthRU (..)
  , RI (..), bigRI (..)
  , P (..), bigP (..)
  ) where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

-- No field type mentions the retained field.
data R where
  MkR :: foreach (n :: Nat) -> Bool -> R

big :: R -> Type
big (MkR _ True) = Int
big (MkR _ False) = Bool

-- The right-hand side uses the retained field.
bigN :: R -> Type
bigN (MkR n _) = Vec n Bool

-- A later field type mentions the retained field.
data D where
  MkD :: foreach (n :: Nat) -> Vec n Bool -> D

bigD :: D -> Type
bigD (MkD _ _) = Int

-- The right-hand side uses a field whose type mentions the retained field.
bigDV :: D -> Type
bigDV (MkD n v) = Proxy v

-- The same with a wildcard on the retained field.
bigDW :: D -> Type
bigDW (MkD _ v) = Proxy v

-- The retained constructor is under an ordinary constructor.
data WrapD = WrapD D | NoWrapD

bigWD :: WrapD -> Type
bigWD (WrapD (MkD _ _)) = Int
bigWD NoWrapD = Bool

-- The datatype mixes ordinary and retained constructors.
data RU where
  RULeaf :: RU
  RUNode :: foreach (k :: Nat) -> RU -> RU

bigRU :: RU -> Type
bigRU RULeaf = Int
bigRU (RUNode _ _) = Bool

depthRU :: RU -> Type
depthRU RULeaf = Int
depthRU (RUNode _ t) = Maybe (depthRU t)

-- The datatype has an index.
data RI (m :: Nat) where
  RILeaf :: RI m
  RINode :: foreach (k :: Nat) -> RI m -> RI m

bigRI :: forall (m :: Nat). RI m -> Type
bigRI RILeaf = Int
bigRI (RINode _ _) = Bool

-- A constructor with two retained fields.
data P where
  PNode :: foreach (a :: Nat) -> foreach (b :: Nat) -> Vec a Bool -> Vec b Bool -> P

bigP :: P -> Type
bigP (PNode a b _ _) = Vec a (Vec b Bool)

-- The tables reduce in this module.
inBig :: big (MkR Z True) :~: Int
inBig = Refl

inBigD :: bigD (MkD (S Z) (VCons True VNil)) :~: Int
inBigD = Refl

inBigDV :: forall (n :: Nat) (v :: Vec n Bool). bigDV (MkD n v) :~: Proxy v
inBigDV = Refl

inBigDW :: forall (n :: Nat) (v :: Vec n Bool). bigDW (MkD n v) :~: Proxy v
inBigDW = Refl

inBigWD :: bigWD ('WrapD (MkD Z VNil)) :~: Int
inBigWD = Refl

inDepthRU :: depthRU (RUNode Z (RUNode (S Z) RULeaf)) :~: Maybe (Maybe Int)
inDepthRU = Refl

inBigRI :: forall (m :: Nat) (k :: Nat) (t :: RI m). bigRI (RINode k t) :~: Bool
inBigRI = Refl
