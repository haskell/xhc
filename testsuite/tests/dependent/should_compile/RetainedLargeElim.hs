{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}

-- Another module reduces the large elimination tables of
-- RetainedLargeElimLib.
module RetainedLargeElim where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:) (Refl))
import RetainedLargeElimLib

bigTrue :: forall (n :: Nat). big (MkR n True) :~: Int
bigTrue = Refl

bigFalse :: big (MkR (S Z) False) :~: Bool
bigFalse = Refl

bigNField :: forall (n :: Nat) (b :: Bool). bigN (MkR n b) :~: Vec n Bool
bigNField = Refl

bigDAny :: forall (n :: Nat) (v :: Vec n Bool). bigD (MkD n v) :~: Int
bigDAny = Refl

bigDVField :: bigDV (MkD (S Z) (VCons False VNil)) :~: Proxy (VCons False VNil)
bigDVField = Refl

bigDWField :: bigDW (MkD (S Z) (VCons False VNil)) :~: Proxy (VCons False VNil)
bigDWField = Refl

bigWDWrap :: forall (n :: Nat) (v :: Vec n Bool). bigWD ('WrapD (MkD n v)) :~: Int
bigWDWrap = Refl

bigWDNo :: bigWD 'NoWrapD :~: Bool
bigWDNo = Refl

bigRULeaf :: bigRU RULeaf :~: Int
bigRULeaf = Refl

bigRUNode :: forall (k :: Nat) (t :: RU). bigRU (RUNode k t) :~: Bool
bigRUNode = Refl

depthRUNode :: forall (k :: Nat) (t :: RU). depthRU (RUNode k t) :~: Maybe (depthRU t)
depthRUNode = Refl

bigRILeaf :: forall (m :: Nat). bigRI (RILeaf :: RI m) :~: Int
bigRILeaf = Refl

bigRINode :: forall (m :: Nat) (k :: Nat) (t :: RI m). bigRI (RINode k t) :~: Bool
bigRINode = Refl

bigPNode :: bigP (PNode Z (S Z) VNil (VCons True VNil)) :~: Vec Z (Vec (S Z) Bool)
bigPNode = Refl
