{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-warnings-deprecations #-}

-- | Positive check: per-binding, per-datatype, and whole-module TRUSTED
-- pragmas satisfy -Werror=non-total without -Wtotality-pragmas, and strictly
-- positive datatypes from a TRUSTED module remain clean for strict TOTAL.
module TotalityTrustedOk where

import Data.Coerce (coerce)
import Foreign.C.Types (CInt)
import TotalityTrustedModProv
import TotalityTrustedModWarnOrder (revOrderTrust)
import TotalityTrustedProv
import Unsafe.Coerce (unsafeCoerce)

data LocalBad = MkLocalBad (LocalBad -> ())
{-# TRUSTED LocalBad #-}

data ClientWrap = MkClientWrap Bad

data ClientModWrap = MkClientModWrap ModBad

{-# TRUSTED localTrust #-}
localTrust :: a -> a
localTrust x = unsafeCoerce x

callFfi :: CInt -> CInt
callFfi = c_abs

callTrusted :: Nat -> Nat
callTrusted n = trustedUnsafe n

callHiddenTrusted :: Nat -> Nat
callHiddenTrusted = useHiddenTrusted

callLocalTrust :: Nat -> Nat
callLocalTrust = localTrust

matchLocalBad :: LocalBad -> ()
matchLocalBad (MkLocalBad f) = f (MkLocalBad f)

matchImportedBad :: Bad -> ()
matchImportedBad (MkBad f) = f (MkBad f)

matchWrapBad :: WrapBad -> ()
matchWrapBad (MkWrapBad b) = useBad b

matchClientWrap :: ClientWrap -> ()
matchClientWrap (MkClientWrap b) = useBad b

castPosMu :: PosMu -> PosMu -> ()
castPosMu = coerce

callModFfi :: CInt -> CInt
callModFfi = modFfi

callModUnsafe :: Plain -> Plain
callModUnsafe = modUnsafe

callModRec :: Int -> Int
callModRec = modRec

callModPure :: Plain -> Int
callModPure = modPure

callModOp :: Plain -> Int
callModOp = modOp

callRevOrder :: Int -> Int
callRevOrder = revOrderTrust

matchModBad :: ModBad -> ()
matchModBad (MkModBad f) = f (MkModBad f)

matchClientModWrap :: ClientModWrap -> ()
matchClientModWrap (MkClientModWrap b) = matchModBad b

-- | Plain is strictly positive inside TotalityTrustedModProv and must NOT be
-- tainted by the module-level TRUSTED pragma.
{-# TOTAL usePlainClean #-}
usePlainClean :: Plain -> Int
usePlainClean (Ok n) = n
usePlainClean Err    = 0
