-- Roadmap card promote-literals: an overloaded numeral at an abstract Num type in a type, as 3 :: a in a term.
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module RoadmapPromoteLiteralsPoly where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

p :: forall a. Num a => Proxy (3 :: a)
p = Proxy
