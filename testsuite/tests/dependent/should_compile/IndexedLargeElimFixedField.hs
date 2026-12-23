{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns, PolyKinds, ScopedTypeVariables, StandaloneKindSignatures #-}

-- A field type that fixes an index to a promoted constructor, as E TI in
-- Add :: E TI -> E TI -> E TI. Each call reduces.
module IndexedLargeElimFixedField where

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

pAdd :: f (Add Lit Lit) :~: Maybe Int
pAdd = Refl

pTru :: f Tru :~: Char
pTru = Refl

-- The term match looks only at the root constructor.
pOpen :: forall (x :: E TI) (y :: E TI). f (Add x y) :~: Maybe (f x)
pOpen = Refl
