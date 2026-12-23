-- Roadmap card standalone-kind-signatures: standalone kind signatures, also for polymorphic recursion.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapStandaloneKindSignatures where

import Data.Kind (Type)

type T :: (Type -> Type) -> Type
data T f = MkT (f Int)

type Nest :: Type -> Type
data Nest a = Nil | Cons a (Nest (Maybe a))

type PK :: forall k. k -> Type
data PK a = MkPK (PK a)
