{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE LinearTypes #-}
module LinearDepCaseDupFail where

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

dupLinear :: foreach (n %1 :: Nat) -> Vec n Int -> (Nat, Nat)
dupLinear n v = case n of
  Z   -> case v of VNil      -> (Z, Z)
  S k -> case v of VCons _ _ -> (k, k)
