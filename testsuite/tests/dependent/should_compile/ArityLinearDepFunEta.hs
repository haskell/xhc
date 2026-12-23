{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LinearTypes #-}
-- Regression test: mkEtaWW must preserve the multiplicity of DepFunTy binders
-- instead of hardcoding ManyTy.
module ArityLinearDepFunEta (etaLin, wrapLin) where

import Data.Proxy (Proxy (..))

data Nat = Z | S Nat

etaLin :: Bool -> foreach (n %1 :: Nat) -> Proxy n -> Nat
etaLin True  = \n Proxy -> n
etaLin False = \n Proxy -> n
{-# NOINLINE etaLin #-}

wrapLin :: Bool -> foreach (n %1 :: Nat) -> Proxy n -> Nat
wrapLin b = etaLin b
