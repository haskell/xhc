{-# LANGUAGE DataKinds, DependentTypes, GADTs, TypeFamilies #-}

-- The table is available here because the data instance is imported.
module DataFamTermTableImportedInstance where

import Data.Type.Equality ((:~:) (Refl))
import DataFamTermTableLib

viaImport :: DF Bool -> Nat -> Nat
viaImport DT n = n
viaImport (DU _) n = S n

localProof :: forall (n :: Nat). viaImport (DU False) n :~: S n
localProof = Refl
