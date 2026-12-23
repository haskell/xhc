{-# LANGUAGE DataKinds, DependentTypes, GADTs, TypeOperators #-}
-- | Regression test: worker/wrapper promotion analysis (unsupportedPromoteVars)
-- and replaceTermVarInType must memoize visited variables so deep chains of
-- dependent GADT equality coercions compile in linear time rather than
-- blowing up exponentially on shared CoVar DAGs.
module NativeWorkWrapDeepCoVarDag where

import Data.Type.Equality ((:~:) (..))

data Nat = Z | S Nat

data Wrap (n :: Nat) where
  MkWrap :: Wrap n

data Chain (k :: Nat) (n :: Nat) where
  C0 :: Chain Z n
  CS :: foreach (m :: Nat) -> (n :~: m) -> (m :~: n) -> Chain k m -> Chain (S k) n

-- 26-step equality chain creating a deep CoVar DAG alongside a promoted
-- absent foreach index (tag).
{-# NOINLINE deepChain #-}
deepChain
  :: foreach (tag :: Nat) (n0 :: Nat)
  -> Chain (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S Z)))))))))))))))))))))))))) n0
  -> Wrap tag
  -> Wrap tag
deepChain _ _ (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl
              (CS _ Refl Refl C0)))))))))))))))))))))))))) w = w
