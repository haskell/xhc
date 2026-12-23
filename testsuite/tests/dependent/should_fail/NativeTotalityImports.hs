{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Werror=non-total-bindings #-}

-- Calls of imported functions use the verdicts of their modules.
module NativeTotalityImports where

import NativeTotalityImportsProv
import NativeTotalityImportsPlain (plainId)
import {-# SOURCE #-} NativeTotalityImportsBoot (bootId)

useAdd :: Nat -> Nat
useAdd n = add n n

usePred :: Nat -> Nat
usePred n = predN n

useLoop :: Nat -> Nat
useLoop n = loopP n

usePlain :: Nat -> Nat
usePlain n = plainId n

useBoot :: Nat -> Nat
useBoot n = bootId n

-- A rule of this module on an imported function.
{-# RULES "double" forall n. double n = Zero #-}

useDouble :: Nat -> Nat
useDouble n = double n
