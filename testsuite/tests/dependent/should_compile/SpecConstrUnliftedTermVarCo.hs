{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- Regression test: SpecConstr must reject out-of-scope runtime Ids (TermVarTy)
-- inside GADT coercions and must not build DepFunTy specialisations over
-- unlifted return types such as (# Int#, Proof n #).
module SpecConstrUnliftedTermVarCo (runProof, stepProof) where

import GHC.Exts (Int#, (+#), (-#))

data Nat = Z | S Nat

data Proof (n :: Nat) where
  MkP :: Proof (S m)

stepProof :: Int# -> Proof (S m) -> (# Int#, Proof (S m) #)
stepProof 0# p@MkP = (# 0#, p #)
stepProof k  p@MkP = case stepProof (k -# 1#) MkP of
  (# acc, q #) -> (# acc +# 1#, q #)
{-# NOINLINE stepProof #-}

runProof :: foreach (n :: Nat) -> Int# -> (# Int#, Proof (S n) #)
runProof _ k = stepProof k MkP
