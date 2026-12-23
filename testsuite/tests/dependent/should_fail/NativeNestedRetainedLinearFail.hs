{-# LANGUAGE BangPatterns, DataKinds, DependentTypes, GADTs, LinearTypes, ListTuplePuns #-}
-- Multi-row nested retained patterns before linear operands must split
-- cleanly left to right with plain algebraic constructors, no inner bangs,
-- and linear usage of every %1 operand.
module NativeNestedRetainedLinearFail where

data Nat = Z | S Nat

data Fin (n :: Nat) where
  FZ :: Fin (S n)
  FS :: Fin n -> Fin (S n)

len :: [a] -> Nat
len [] = Z
len (_ : xs) = S (len xs)

data DTok (p :: (Bool, Bool)) where
  MkDTok :: Int -> DTok p

useDTok :: DTok p %1 -> Int
useDTok (MkDTok k) = k

-- 1. Overlapping prefix nested pattern before %1 must fail (GHC-83605).
overlapPrefix :: forall a. foreach (xs :: [a]) -> Fin (len xs) %1 -> a
overlapPrefix (x : []) FZ = x
overlapPrefix (_ : ys) (FS i) = overlapPrefix ys i

-- 2. Non-left-to-right-disjoint nested patterns before %1 must fail (GHC-83605).
overlapLR :: foreach (p :: (Bool, Bool)) -> DTok p %1 -> Int
overlapLR (_, True) (MkDTok k) = k
overlapLR (True, False) (MkDTok k) = k + 1

-- 3. Inner bang in multi-row nested pattern before %1 must fail (GHC-83605).
nestedBang :: forall a. foreach (xs :: [a]) -> Fin (len xs) %1 -> a
nestedBang (!x : []) FZ = x
nestedBang (_ : (y : _)) (FS FZ) = y

-- 4. Dropping a linear operand in a multi-row nested pattern must fail linearity.
dropLinear :: forall a. foreach (xs :: [a]) -> Fin (len xs) %1 -> a
dropLinear (x : []) _ = x
dropLinear (_ : (y : _)) (FS FZ) = y

-- 5. Duplicating a linear operand in a multi-row nested pattern must fail linearity.
dupLinear :: foreach (p :: (Bool, Bool)) -> DTok p %1 -> (Int, Int)
dupLinear (True, _) t = (useDTok t, useDTok t)
dupLinear (False, True) t = (useDTok t, 0)
dupLinear (False, False) t = (useDTok t, 1)
