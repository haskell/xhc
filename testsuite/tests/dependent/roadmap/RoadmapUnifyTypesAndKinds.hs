-- Roadmap card unify-types-and-kinds: Type :: Type, and Type as an ordinary type argument.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapUnifyTypesAndKinds where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))

data T :: Type -> Type where
  MkT :: T Int

p :: Proxy Type
p = Proxy @Type

q :: Proxy (Type :: Type)
q = Proxy
