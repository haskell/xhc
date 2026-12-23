{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns, PolyKinds #-}

-- Large eliminations over a domain with a closed index, over a domain
-- whose arguments are not distinct type variables, and over a
-- kind-polymorphic domain.
module IndexedLargeElimDomain where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data KA (n :: Nat) where
  KZ :: KA Z
  KS :: KA (S Z)

-- A closed index of a kind other than Type, with vanilla constructors.
data RU (m :: Nat) where
  RULeaf :: RU m
  RUNode :: RU m -> RU m

uniformZ :: RU Z -> Type
uniformZ RULeaf = Int
uniformZ (RUNode _) = Bool

pUZ :: uniformZ RULeaf :~: Int
pUZ = Refl

data RB (b :: Bool) where
  RBMk :: RB b

rb :: RB True -> Type
rb RBMk = Int

pRB :: rb RBMk :~: Int
pRB = Refl

-- The closed index refutes KS.
mono :: KA Z -> Type
mono KZ = Int

pMono :: mono KZ :~: Int
pMono = Refl

-- The row for KS is inaccessible, so the table drops it.
monoBoth :: KA Z -> Type
monoBoth KZ = Int
monoBoth KS = Bool

pMB :: monoBoth KZ :~: Int
pMB = Refl

data E a where
  EI :: E Int
  EB :: E Bool

ei :: E Int -> Type
ei EI = Bool

pEi :: ei EI :~: Bool
pEi = Refl

-- An existential constructor of a datatype without parameters.
data Some where
  MkSome :: a -> Some

sm :: Some -> Type
sm (MkSome _) = Int

pSome :: sm (MkSome True) :~: Int
pSome = Refl

-- Domain arguments that are not type variables.
data Box a = MkBox a

fm :: forall (a :: Type). Box (Maybe a) -> Type
fm (MkBox _) = Int

pFm :: fm (MkBox (Nothing :: Maybe Bool)) :~: Int
pFm = Refl

fx :: forall (n :: Nat). Box (KA n) -> Type
fx (MkBox KZ) = Int
fx (MkBox KS) = Bool

pFx :: fx (MkBox KS) :~: Bool
pFx = Refl

-- A kind-polymorphic domain.
data P (a :: k) where
  MkP :: P a

kp :: forall k (a :: k). P a -> Type
kp MkP = Int

pKp :: kp (MkP :: P Int) :~: Int
pKp = Refl
