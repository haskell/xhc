{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- Another module reduces the large elimination tables of
-- IndexedLargeElimLib.
module IndexedLargeElim where

import Data.Type.Equality ((:~:) (Refl))
import IndexedLargeElimLib

pKZ :: fixed KZ :~: Int
pKZ = Refl

pVC :: big (VC True VN) :~: Bool
pVC = Refl

pRec :: bigV (VC True (VC False VN)) :~: Maybe (Maybe Int)
pRec = Refl

pRecNamed :: bigV namedV :~: Maybe (Maybe Int)
pRecNamed = Refl

useNamedV :: foreach (v :: V (S (S Z))) -> v :~: namedV -> Int
useNamedV _ Refl = 1

pUseNamed :: Int
pUseNamed = useNamedV namedV Refl

pUZ :: uniformZ (RUNode RULeaf) :~: Bool
pUZ = Refl

pG1 :: g KS :~: Bool
pG1 = Refl

pKind :: kindFixed TKT :~: Bool
pKind = Refl

pSibling :: sibling (WP KS KS) :~: Bool
pSibling = Refl

pField :: fixedField (Add Lit Lit) :~: Maybe Int
pField = Refl

pFieldOpen :: forall (x :: E TI) (y :: E TI). fixedField (Add x y) :~: Maybe (fixedField x)
pFieldOpen = Refl

pRetained :: forall (m :: Nat). retained (RKS m) :~: V m
pRetained = Refl
