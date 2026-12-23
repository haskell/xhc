{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LinearTypes #-}
-- Provider module exporting a function with shadowed multiplicity variable m
-- used in a retained foreach binder's multiplicity.
module TidyDepFunMultProv (Nat(..), Proxy(..), MBox(..), shadowedMult) where

import Data.Proxy (Proxy (..))
import GHC.Types (Multiplicity)

data Nat = Z | S Nat

data MBox (m :: Multiplicity) a where
  MkMBox :: a %m -> MBox m a

shadowedMult
  :: forall (m :: Multiplicity). (Int %m -> Int) -> Int %m
  -> forall (m :: Multiplicity). foreach (n %m :: Nat) -> Proxy n -> (Int, MBox m Nat)
shadowedMult f x n Proxy = (f x, MkMBox n)
