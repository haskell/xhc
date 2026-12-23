{-# LANGUAGE DependentTypes, LinearTypes #-}
-- Check that -Wimplicit-function-quantification inspects the multiplicity of
-- a retained foreach binder. See Note [Implicitly quantified functions] in
-- GHC.Tc.Gen.HsType.
module NativeImplicitFunctionDepMult where

import GHC.Types (Multiplicity)

data Nat = Z | S Nat

data Proxy (n :: Nat) = MkProxy

fOnly :: foreach (n %((f m) :: Multiplicity) :: Nat) -> Proxy n -> Nat
fOnly n MkProxy = n
