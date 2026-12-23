-- Roadmap card clean-up-the-language: several cleaned-up features together: a standalone kind signature, an @k binder, a namespaced import, the tilde operator and NoListTuplePuns.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapCleanUpTheLanguage where

import Data.Kind (Type)
import Data.Type.Equality (type (~))
import GHC.Types (List)

type P :: forall k. k -> Type
data P @k (a :: k) = MkP

f :: a ~ Int => List a -> Int
f xs = sum xs

p :: P Maybe
p = MkP
