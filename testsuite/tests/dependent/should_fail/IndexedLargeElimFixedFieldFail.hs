{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures #-}

-- The call on a variable stays stuck.
module IndexedLargeElimFixedFieldFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Ty = TI | TB

data E (t :: Ty) where
  Lit :: E TI
  Add :: E TI -> E TI -> E TI
  Tru :: E TB

f :: forall (t :: Ty). E t -> Type
f Lit = Int
f (Add a _) = Maybe (f a)
f Tru = Char

rE :: forall (e :: E TI). f e :~: Int
rE = Refl
