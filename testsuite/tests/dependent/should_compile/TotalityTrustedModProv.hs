{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-totality-pragmas -Wno-warnings-deprecations #-}

-- | Whole-module TRUSTED provider (WARNING before TRUSTED, explicit export
-- list): bindings and DFuns are uniformly trusted (except explicit PARTIAL),
-- non-positive datatypes become TRUSTED, and strictly positive datatypes stay
-- clean and untainted.
module TotalityTrustedModProv
  {-# WARNING "internal trust boundary" #-}
  {-# TRUSTED #-}
  ( Plain (..)
  , ModBad (..)
  , ModWrap (..)
  , ModClass (..)
  , modFfi
  , modUnsafe
  , modRec
  , modPure
  , modPartial
  ) where

import Foreign.C.Types (CInt (..))
import Unsafe.Coerce (unsafeCoerce)

data Plain = Ok Int | Err

data ModBad = MkModBad (ModBad -> ())

data ModWrap = MkModWrap ModBad

class ModClass a where
  modOp :: a -> Int

instance ModClass Plain where
  modOp _ = unsafeCoerce (0 :: Int)

foreign import ccall unsafe "stdlib.h abs" modFfi :: CInt -> CInt

modUnsafe :: a -> a
modUnsafe = unsafeCoerce

modRec :: Int -> Int
modRec n = modRec (n + 1)

modPure :: Plain -> Int
modPure (Ok n) = n
modPure Err    = 0

{-# PARTIAL modPartial #-}
modPartial :: Int -> Int
modPartial x = x
