-- Roadmap card promote-literals: numerals at kind Integer, also negative.
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns, NegativeLiterals #-}
module RoadmapPromoteLiteralsInteger where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

a :: Proxy (5 :: Integer)
a = Proxy

b :: Proxy (-5 :: Integer)
b = Proxy
