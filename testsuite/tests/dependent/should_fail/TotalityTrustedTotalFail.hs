{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-warnings-deprecations #-}

-- | Strict TOTAL must reject direct and transitive reliance on per-binding,
-- per-datatype, and whole-module TRUSTED pragmas, and PARTIAL overrides inside
-- a TRUSTED module must still fail as PARTIAL.
module TotalityTrustedTotalFail where

import Data.Coerce (coerce)
import Foreign.C.Types (CInt)
import TotalityTrustedModProv
import TotalityTrustedProv
import Unsafe.Coerce (unsafeCoerce)

data LocalBad = MkLocalBad (LocalBad -> ())
{-# TRUSTED LocalBad #-}

{-# TRUSTED localTrust #-}
{-# TOTAL localTrust #-}
localTrust :: a -> a
localTrust x = unsafeCoerce x

{-# TOTAL callFfi #-}
callFfi :: CInt -> CInt
callFfi = c_abs

{-# TOTAL callImportedTrusted #-}
callImportedTrusted :: Nat -> Nat
callImportedTrusted n = trustedUnsafe n

{-# TOTAL callHiddenTrusted #-}
callHiddenTrusted :: Nat -> Nat
callHiddenTrusted = useHiddenTrusted

{-# TOTAL callImportedPosFun #-}
callImportedPosFun :: Bad -> ()
callImportedPosFun = useBad

{-# TOTAL matchImportedBad #-}
matchImportedBad :: Bad -> ()
matchImportedBad (MkBad f) = f (MkBad f)

{-# TOTAL matchImportedWrap #-}
matchImportedWrap :: WrapBad -> Bad
matchImportedWrap (MkWrapBad b) = b

{-# TOTAL matchLocalBad #-}
matchLocalBad :: LocalBad -> ()
matchLocalBad (MkLocalBad f) = f (MkLocalBad f)

{-# TOTAL castPosMu #-}
castPosMu :: PosMu -> PosMu -> ()
castPosMu = coerce

{-# TOTAL callModPure #-}
callModPure :: Plain -> Int
callModPure = modPure

{-# TOTAL callModFfi #-}
callModFfi :: CInt -> CInt
callModFfi = modFfi

{-# TOTAL callModOp #-}
callModOp :: Plain -> Int
callModOp = modOp

{-# TOTAL matchModBad #-}
matchModBad :: ModBad -> ()
matchModBad (MkModBad f) = f (MkModBad f)

{-# TOTAL matchModWrap #-}
matchModWrap :: ModWrap -> ModBad
matchModWrap (MkModWrap b) = b

{-# TOTAL callModPartial #-}
callModPartial :: Int -> Int
callModPartial = modPartial
