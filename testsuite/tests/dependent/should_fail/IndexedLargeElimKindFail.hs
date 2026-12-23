{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures #-}

-- The calls on a variable stay stuck. The term match looks at t first.
module IndexedLargeElimKindFail where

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

rF :: forall (t :: T Int). f t :~: Int
rF = Refl

-- The catch-all row must not fire past the TI row.
rG :: forall (t :: T True). g t :~: Bool
rG = Refl
