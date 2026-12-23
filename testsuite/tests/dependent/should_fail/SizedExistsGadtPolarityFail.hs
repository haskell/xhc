{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, ExistentialTypes, GADTs, PolyKinds, RankNTypes, SizedTypes #-}
-- Regression test: ExistsTy binder kinds, GADT existential kinds, GADT
-- equality constraints, and GADT theta constraints mentioning a container
-- parameter must fail closed to SizeInvariant.
module SizedExistsGadtPolarityFail where

import Data.Kind (Type)
import GHC.Size

data NonEmpty (i :: Size) where
  MkNE :: forall (i :: Size) (j :: Size). (j <# i) => NonEmpty i

-- Parameter `k` occurs only in the kind of an ExistsTy binder (`exists (x :: k). Int`).
data ExKindBox (k :: Type) = MkExKindBox (exists (x :: k). Int)
data BadExKind (i :: Size) = MkBadExKind (ExKindBox (NonEmpty i))

-- Parameter `k` occurs only in the kind of a GADT existential type variable.
data GadtExKind (k :: Type) where
  MkGadtExKind :: forall (k :: Type) (x :: k). GadtExKind k
data BadGadtExKind (i :: Size) = MkBadGadtExKind (GadtExKind (NonEmpty i))

-- Parameter `a` occurs in a GADT equality constraint.
data GadtEqBox a where
  MkGadtEqBox :: (a ~ Int) => GadtEqBox a
data BadGadtEq (i :: Size) = MkBadGadtEq (GadtEqBox (NonEmpty i))

-- Parameter `a` occurs in a GADT theta constraint.
data GadtThBox a where
  MkGadtThBox :: Eq a => GadtThBox a
data BadGadtTh (i :: Size) = MkBadGadtTh (GadtThBox (NonEmpty i))
