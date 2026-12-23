{-# LANGUAGE DependentTypes, PolyKinds, TypeFamilies #-}
-- A kind-polymorphic unmatchable type family at a promoted data constructor
-- field is checked once without leaking metavariables from a discarded pass.
module PromotedConFieldPolyFam where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import GHC.Matchability (U)

data Nat = Z | S Nat

data F (n :: Nat) where
  FLeaf :: F n
  FNode :: foreach (g :: Nat -> Nat) -> F n -> F n

data FT where
  MkFT :: forall (g :: Nat %U -> Type) -> FT

type family H (x :: k) :: Nat
type family HType (x :: k) :: Type

okNat :: Proxy (FNode H (FLeaf @Z)) -> ()
okNat _ = ()

okType :: Proxy (MkFT HType) -> ()
okType _ = ()
