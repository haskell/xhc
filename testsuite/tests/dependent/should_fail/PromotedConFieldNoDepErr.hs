{-# LANGUAGE AllowAmbiguousTypes, DataKinds, TypeFamilies #-}
-- Without DependentTypes, an unmatchable field of an imported promoted data
-- constructor must be checked once without a speculative inference pass.
module PromotedConFieldNoDepErr where

import Data.Proxy (Proxy)
import PromotedConFieldNoDepLib

type family TakeNat (a :: Nat) (x :: Nat) :: Nat

bad :: Proxy ('FNode (TakeNat _) 'FLeaf) -> ()
bad _ = ()
