{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE LinearTypes #-}
module Main where

data Nat = Z | S Nat deriving Show

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

useLinear :: foreach (n %1 :: Nat) -> Vec n Int -> (Nat, Int)
useLinear n v = case n of
  Z   -> case v of VNil      -> (Z, 0)
  S k -> case v of VCons x _ -> (k, x)

main :: IO ()
main = do
  print (useLinear Z VNil)
  print (useLinear (S Z) (VCons 7 VNil))
