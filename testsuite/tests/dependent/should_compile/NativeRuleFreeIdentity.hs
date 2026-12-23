{-# LANGUAGE DependentTypes #-}

-- A rule-free identity function in a type gives the same result at -O1
-- as at -O0. The test runs at -O1, where rewrite rules are enabled.
module NativeRuleFreeIdentity where

import Data.Kind (Type)
import GHC.Matchability (U)
import NativeRuleFreeIdentityProv (Fin (..), Nat (..), One, polyId (..))

prelude :: id Bool
prelude = True

at1 :: forall (b :: Nat %U -> Type). b One -> b One
at1 x = x

preludeAt :: Fin One
preludeAt = at1 @(id Fin) FZ

imported :: Fin (polyId One)
imported = FZ
