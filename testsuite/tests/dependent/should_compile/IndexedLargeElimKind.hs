{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures #-}

-- A constructor that fixes the kind of an index, as TI :: T Int with
-- T :: forall k. k -> Type. Each call reduces.
module IndexedLargeElimKind where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

type T :: forall k. k -> Type
data T a where
  TI :: T Int
  TT :: T True

f :: forall k (a :: k). T a -> Type
f TI = Int
f TT = Bool

g :: forall k (a :: k). T a -> Type
g TI = Int
g _ = Bool

pF1 :: f TI :~: Int
pF1 = Refl

pF2 :: f TT :~: Bool
pF2 = Refl

pG1 :: g TI :~: Int
pG1 = Refl

pG2 :: g TT :~: Bool
pG2 = Refl
