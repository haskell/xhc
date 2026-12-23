{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-totality-pragmas #-}

-- | Provider module exporting per-binding TRUSTED functions, a TRUSTED foreign
-- import, an unexported TRUSTED helper, per-datatype TRUSTED datatypes, and a
-- TERMINATING function across .hi.
module TotalityTrustedProv
  ( Nat (..)
  , c_abs
  , trustedUnsafe
  , useHiddenTrusted
  , Bad (..)
  , WrapBad (..)
  , PosMu (..)
  , useBad
  , unPosMu
  , loopy
  ) where

import Data.Coerce (coerce)
import Foreign.C.Types (CInt (..))
import Unsafe.Coerce (unsafeCoerce)

data Nat = Zero | Succ Nat

foreign import ccall unsafe "stdlib.h abs" c_abs :: CInt -> CInt
{-# TRUSTED c_abs #-}

{-# TRUSTED trustedUnsafe #-}
trustedUnsafe :: a -> b
trustedUnsafe = unsafeCoerce

{-# TRUSTED hiddenTrusted #-}
hiddenTrusted :: Nat -> Nat
hiddenTrusted n = unsafeCoerce n

useHiddenTrusted :: Nat -> Nat
useHiddenTrusted = hiddenTrusted

data Bad = MkBad (Bad -> ())
{-# TRUSTED Bad #-}

data WrapBad = MkWrapBad Bad

newtype PosMu = MkPosMu (PosMu -> ())
{-# TRUSTED PosMu #-}

useBad :: Bad -> ()
useBad (MkBad f) = f (MkBad f)

unPosMu :: PosMu -> PosMu -> ()
unPosMu = coerce

{-# TERMINATING loopy #-}
loopy :: Nat -> Nat
loopy Zero     = Zero
loopy (Succ n) = loopy (Succ n)
