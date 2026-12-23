{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-warnings-deprecations #-}

-- | Verify that -Werror=totality-pragmas flags both TERMINATING and TRUSTED
-- assumptions (per-binding, per-datatype, and whole-module) while leaving
-- strictly positive datatypes from a TRUSTED module untainted.
module TotalityPragmasGroupFail where

import Foreign.C.Types (CInt)
import TotalityTrustedModProv
import TotalityTrustedProv

data ClientWrap = MkClientWrap Bad

data ClientModWrap = MkClientModWrap ModBad

useLoopy :: Nat -> Nat
useLoopy = loopy

useFfi :: CInt -> CInt
useFfi = c_abs

useHidden :: Nat -> Nat
useHidden = useHiddenTrusted

usePos :: Bad -> ()
usePos = useBad

useWrap :: WrapBad -> Bad
useWrap (MkWrapBad b) = b

useModPure :: Plain -> Int
useModPure = modPure

useModOp :: Plain -> Int
useModOp = modOp

useModWrap :: ModWrap -> ModBad
useModWrap (MkModWrap b) = b

-- | Clean total function matching Plain: must NOT trigger any pragma warning.
usePlainClean :: Plain -> Int
usePlainClean (Ok n) = n
usePlainClean Err    = 0
