{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-warnings-deprecations #-}

-- | Verify that -Werror=trusted-pragmas flags per-binding, per-datatype, and
-- whole-module TRUSTED assumptions while staying silent on TERMINATING and
-- untainted datatypes.
module TotalityTrustedOnlyFail where

import Foreign.C.Types (CInt)
import TotalityTrustedModProv
import TotalityTrustedProv

data ClientWrap = MkClientWrap Bad

-- Must NOT trigger -Wtrusted-pragmas.
useLoopy :: Nat -> Nat
useLoopy = loopy

-- Must NOT trigger -Wtrusted-pragmas.
usePlainClean :: Plain -> Int
usePlainClean (Ok n) = n
usePlainClean Err    = 0

useFfi :: CInt -> CInt
useFfi = c_abs

useHidden :: Nat -> Nat
useHidden = useHiddenTrusted

usePos :: Bad -> ()
usePos = useBad

useModPure :: Plain -> Int
useModPure = modPure
