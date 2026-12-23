{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

module IndexedLargeElimFam where

import Data.Type.Equality ((:~:) (Refl))
import IndexedLargeElimFamLib

pWV :: w (WP KZ KGV) :~: Bool
pWV = Refl
