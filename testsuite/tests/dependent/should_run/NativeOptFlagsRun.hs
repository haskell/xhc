{-# LANGUAGE DependentTypes #-}
-- Verify -O2 -flate-specialise -fworker-wrapper-cbv -fspec-eval-dictfun
-- with Core and STG lint on native dependent Core, including higher-order
-- strict retained function and dictionary-qualified arguments.
module Main where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

{-# NOINLINE sumVec #-}
sumVec :: Num a => foreach (n :: Nat) -> Vec n a -> a
sumVec Z VNil = 0
sumVec (S n) (VCons x xs) = x + sumVec n xs

-- Strict higher-order retained function argument (exercises -fworker-wrapper-cbv).
{-# NOINLINE applyRetainedStrict #-}
applyRetainedStrict :: (foreach (n :: Nat) -> Vec n Int -> Int)
                    -> foreach (m :: Nat) -> Vec m Int -> Int
applyRetainedStrict f m xs = f `seq` f m xs

-- Strict higher-order dictionary-qualified retained function argument.
{-# NOINLINE applyDictRetainedStrict #-}
applyDictRetainedStrict :: (forall a. Num a => foreach (n :: Nat) -> Vec n a -> a)
                        -> foreach (m :: Nat) -> Vec m Int -> Int
applyDictRetainedStrict f m xs = f `seq` f m xs

-- Trigger late specialisation through a loop calling an overloaded retained function.
{-# NOINLINE loopSum #-}
loopSum :: Num a => Int -> foreach (n :: Nat) -> Vec n a -> a -> a
loopSum 0 _ _ acc = acc
loopSum k n xs acc = loopSum (k - 1) n xs (acc + sumVec n xs)

main :: IO ()
main = do
  let n3 = S (S (S Z))
      v3 = VCons (10 :: Int) (VCons 20 (VCons 30 VNil))
  print (applyRetainedStrict sumVec n3 v3)
  print (applyDictRetainedStrict sumVec n3 v3)
  print (loopSum 4 n3 v3 (0 :: Int))
