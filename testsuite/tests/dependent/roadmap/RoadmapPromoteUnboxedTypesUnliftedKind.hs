-- Roadmap card promote-unboxed-types: a type family over the unlifted kind Int# (GHC #14180).
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns, MagicHash, TypeFamilies #-}
module RoadmapPromoteUnboxedTypesUnliftedKind where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.Exts (Int#)

type family IsZero (x :: Int#) :: Bool where
  IsZero 0# = True
  IsZero _ = False
