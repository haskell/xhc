{-# LANGUAGE DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- Another module reduces the tables of StrictFieldTermTableLib.
module StrictFieldTermTable where

import Data.Type.Equality ((:~:) (Refl))
import StrictFieldTermTableLib

pK :: fk (KRZ True) :~: Z
pK = Refl

-- The open argument m needs the table.
pK2 :: forall (m :: Nat). fk2 (KRZ False) m :~: m
pK2 = Refl

-- A lazy field can be a rigid variable.
pKS :: forall (b :: Bool) (m :: Nat). fk2 (KRS b) m :~: S m
pKS = Refl

pB :: forall (m :: Nat). fb (MkSB True) m :~: S m
pB = Refl

pNoB :: forall (m :: Nat). fb NoSB m :~: S (S m)
pNoB = Refl

pP :: forall (m :: Nat). fp (MkSP True) m :~: m
pP = Refl

pNested :: forall (m :: Nat). choose (MkBox (Both True False)) m :~: m
pNested = Refl
