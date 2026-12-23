{-# LANGUAGE DependentTypes, GADTs, LinearTypes, Modifiers #-}
module HaddockDependentSignatures where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import GHC.Matchability (U)

data Flag (b :: Bool) where
  Yes :: Flag 'True
  No :: Flag 'False

linearFlag :: foreach (b %1 :: Bool) -> Flag b
linearFlag True = Yes
linearFlag False = No

acceptsOpen :: forall (f :: Type %U -> Type). Proxy f -> Proxy f
acceptsOpen = id
