{-# LANGUAGE DependentTypes #-}
-- A branch of a motive that rebinds the name of its scrutinee n accepts n in
-- the kind of t. Another index that is out of scope stays an error: e escapes
-- its let. See Note [Kind-dependent variables of a dependent case] in
-- GHC.Tc.Gen.Match.
module NativeDepCaseKindDependentLeak where

import Data.Proxy (Proxy (Proxy))

data Nat = Z | S Nat

data Tag (n :: Nat) = MkTag

data Q (n :: Nat) (t :: Tag n) = MkQ

data Vec (n :: Nat) where
  VNil  :: Vec Z
  VCons :: Int -> Vec n -> Vec (S n)
remember :: foreach (k :: Nat) -> Proxy k
remember _ = Proxy

-- The index e escapes its let in a branch of a motive with a kind-dependent value.
leak :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Vec n -> Int
leak n @t q v = case n of
  Z   -> case (q :: Q Z t) of
    MkQ -> case v of
      VNil -> 0
  S _ -> case (let e = S Z in remember e) of
    Proxy -> 1
