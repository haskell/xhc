{-# LANGUAGE DependentTypes #-}

-- Definitions for SameModuleIndexedHelper: recursive functions on an indexed
-- GADT calling either an imported or a same-module certified helper.
module SameModuleIndexedHelperDefs (
    Nat (..),
    SNat (..),
    addSSame (..),
    gImp (..),
    gSame (..),
) where

import SameModuleIndexedHelperLib (Nat (..), addSImp (..))

data SNat (n :: Nat) where
    SZ :: SNat Z
    SS :: SNat n -> SNat (S n)

addSSame :: Nat -> Nat
addSSame x = S x

gImp :: SNat n -> Nat
gImp SZ = Z
gImp (SS n) = addSImp (gImp n)

gSame :: SNat n -> Nat
gSame SZ = Z
gSame (SS n) = addSSame (gSame n)
