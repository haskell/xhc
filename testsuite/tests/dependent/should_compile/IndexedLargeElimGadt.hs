{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- A large elimination over a datatype with constructors that fix an index
-- of their result type gets a source table.
module IndexedLargeElimGadt where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data KA (n :: Nat) where
  KZ :: KA Z
  KS :: KA (S Z)

fixed :: forall (n :: Nat). KA n -> Type
fixed KZ = Int
fixed KS = Bool

pKZ :: fixed KZ :~: Int
pKZ = Refl

pKS :: fixed KS :~: Bool
pKS = Refl

-- A constructor with a free index and a constructor with a fixed index.
data KM (n :: Nat) where
  KMU :: KM n
  KMF :: KM (S Z)

mixed :: forall (n :: Nat). KM n -> Type
mixed KMU = Int
mixed KMF = Bool

pMU :: mixed (KMU :: KM Z) :~: Int
pMU = Refl

pMF :: mixed KMF :~: Bool
pMF = Refl

-- The right-hand side uses the equality that the match gives.
idx :: forall (n :: Nat). KA n -> Type
idx KZ = type (Proxy (KZ :: KA n))
idx KS = type (Proxy (KS :: KA n))

pIdx :: idx KZ :~: Proxy KZ
pIdx = Refl

-- A constructor whose result type repeats a variable.
data Eq2 (a :: Nat) (b :: Nat) where
  R :: Eq2 a a

same :: forall (a :: Nat) (b :: Nat). Eq2 a b -> Type
same R = Int

pSame :: same (R :: Eq2 Z Z) :~: Int
pSame = Refl

-- An index of kind Type.
data E a where
  EI :: E Int
  EB :: E Bool

ev :: forall a. E a -> Type
ev EI = Maybe Int
ev EB = Maybe Bool

pEI :: ev EI :~: Maybe Int
pEI = Refl
