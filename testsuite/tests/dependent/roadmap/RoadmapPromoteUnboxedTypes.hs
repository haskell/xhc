-- Roadmap card promote-unboxed-types: a promoted constructor with an Int field, and a closed family that matches I# 3#.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns, MagicHash, TypeFamilies #-}
module RoadmapPromoteUnboxedTypes where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.Exts (Int (I#))

data P = MkP Int

data Q :: P -> Type where
  MkQ :: Q (MkP 3)

q :: Q (MkP 3)
q = MkQ

type IsThree :: Int -> Bool
type family IsThree x where
  IsThree (I# 3#) = True
  IsThree _ = False

t1 :: IsThree (I# 3#) :~: True
t1 = Refl

t2 :: IsThree 3 :~: True
t2 = Refl
