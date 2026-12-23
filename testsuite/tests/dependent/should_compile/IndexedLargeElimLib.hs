{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns, PolyKinds, StandaloneKindSignatures #-}

-- Large eliminations over indexed datatypes. Their uses in types reduce in
-- IndexedLargeElim.
module IndexedLargeElimLib
  ( Nat (..), KA (..), V (..), RU (..)
  , fixed (..), big (..), bigV (..), namedV (..), uniformZ (..), g (..)
  , TK (..), kindFixed (..), W (..), sibling (..), Ty (..), E (..), fixedField (..)
  , RK (..), retained (..)
  ) where

import Data.Kind (Type)

data Nat = Z | S Nat

-- A constructor that fixes an index.
data KA (n :: Nat) where
  KZ :: KA Z
  KS :: KA (S Z)

fixed :: forall (n :: Nat). KA n -> Type
fixed KZ = Int
fixed KS = Bool

-- A constructor with an existential.
data V (n :: Nat) where
  VN :: V Z
  VC :: Bool -> V n -> V (S n)

big :: forall (n :: Nat). V n -> Type
big VN = Int
big (VC _ _) = Bool

-- A recursive call at another index.
bigV :: forall (n :: Nat). V n -> Type
bigV VN = Int
bigV (VC _ v) = Maybe (bigV v)

namedV :: V (S (S Z))
namedV = VC True (VC False VN)

-- A closed index.
data RU (m :: Nat) where
  RULeaf :: RU m
  RUNode :: RU m -> RU m

uniformZ :: RU Z -> Type
uniformZ RULeaf = Int
uniformZ (RUNode _) = Bool

-- An expanded catch-all row.
g :: forall (n :: Nat). KA n -> Type
g KZ = Int
g _ = Bool

-- A constructor that fixes the kind of an index.
type TK :: forall k. k -> Type
data TK a where
  TKI :: TK Int
  TKT :: TK True

kindFixed :: forall k (a :: k). TK a -> Type
kindFixed TKI = Int
kindFixed TKT = Bool

-- Two fields that share an index.
data W (n :: Nat) where
  WP :: KA n -> KA n -> W n

sibling :: forall (n :: Nat). W n -> Type
sibling (WP KZ KZ) = Int
sibling (WP KS KS) = Bool

-- A field type that fixes an index to a promoted constructor.
data Ty = TI | TB

data E (t :: Ty) where
  Lit :: E TI
  Add :: E TI -> E TI -> E TI
  Tru :: E TB

fixedField :: forall (t :: Ty). E t -> Type
fixedField Lit = Int
fixedField (Add a _) = Maybe (fixedField a)
fixedField Tru = Char

-- A constructor with a retained field and a fixed index.
data RK (n :: Nat) where
  RKZ :: RK Z
  RKS :: foreach (m :: Nat) -> RK (S m)

retained :: forall (n :: Nat). RK n -> Type
retained RKZ = Int
retained (RKS m) = V m
