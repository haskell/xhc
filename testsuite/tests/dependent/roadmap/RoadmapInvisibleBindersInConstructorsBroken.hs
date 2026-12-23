-- Roadmap card invisible-binders-in-constructors: an @a binder in a pattern synonym (GHC #27642).
-- Desired: this module compiles.
-- GHC does not do this yet, so the test is marked as expected to fail.
{-# LANGUAGE DependentTypes, NoListTuplePuns, PatternSynonyms #-}
module RoadmapInvisibleBindersInConstructorsBroken where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

data T where
  MkT :: forall a. Show a => a -> T

pattern P :: () => forall a. Show a => a -> T
pattern P @a y <- MkT @a y
