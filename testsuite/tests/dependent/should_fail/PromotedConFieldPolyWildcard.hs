{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, PolyKinds, TypeFamilies #-}
-- With DependentTypes, an already-unmatchable family application at a promoted
-- constructor field must be checked once without leaking a discarded wildcard.
module PromotedConFieldPolyWildcard where

import Data.Proxy (Proxy)
import PromotedConFieldNoDepLib

type family GoodHead (a :: k) (x :: Nat) :: Nat

bad :: Proxy (FNode (GoodHead _) (FLeaf @Z)) -> ()
bad _ = ()
