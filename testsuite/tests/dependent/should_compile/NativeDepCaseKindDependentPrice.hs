{-# LANGUAGE DependentTypes #-}
-- The motive does not abstract a value whose type mentions a type variable
-- whose kind mentions n. The branch Given n ~ Z still rewrites n in
-- plus n n (Note [Rewriting with a Given on a retained index] in
-- GHC.Tc.Solver.Rewrite), so the pattern-match checker knows that the branch
-- cannot reach V1 and reports no warning. See Note [Kind-dependent variables
-- of a dependent case] in GHC.Tc.Gen.Match.
module NativeDepCaseKindDependentPrice where

import Data.Proxy (Proxy (Proxy))

data Nat = Z | S Nat

data Tag (n :: Nat) = MkTag

data Q (n :: Nat) (t :: Tag n) = MkQ

data Vec (n :: Nat) where
  VNil  :: Vec Z
  VCons :: Int -> Vec n -> Vec (S n)
plus :: Nat -> Nat -> Nat
plus Z m = m
plus (S k) m = S (plus k m)

data V (n :: Nat) (t :: Tag n) (k :: Nat) where
  V0 :: V n t Z
  V1 :: V n t (S k)

-- v mentions n through the kind of t, so the motive does not abstract it.
-- In the Z branch, plus n n is Z, so V1 is impossible.
price :: foreach (n :: Nat) -> forall (t :: Tag n). V n t (plus n n) -> Int
price n @t v = case n of
  Z   -> case v of V0 -> 0
  S _ -> 1
