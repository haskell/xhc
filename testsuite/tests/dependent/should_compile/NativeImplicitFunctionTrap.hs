{-# LANGUAGE DependentTypes #-}
-- 'double' is not in scope, so the signature quantifies a type variable
-- 'double' of kind N -> N. See Note [Implicitly quantified functions] in
-- GHC.Tc.Gen.HsType.
module NativeImplicitFunctionTrap where

data N = Z | S N

data P (n :: N) where
  MkP :: P n

claim :: P (double Z) -> P (double Z)
claim p = p
