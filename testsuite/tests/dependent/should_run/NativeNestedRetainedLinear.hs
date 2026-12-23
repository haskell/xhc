{-# LANGUAGE DataKinds, DependentTypes, GADTs, LinearTypes, ListTuplePuns #-}
module Main where

data Nat = Z | S Nat

data Fin (n :: Nat) where
  FZ :: Fin (S n)
  FS :: Fin n -> Fin (S n)

len :: [a] -> Nat
len [] = Z
len (_ : xs) = S (len xs)

data DTok (p :: (Bool, Bool)) where
  DTokTT :: Int -> DTok '(True, True)
  DTokTF :: Int -> DTok '(True, False)
  DTokFT :: Int -> DTok '(False, True)
  DTokFF :: Int -> DTok '(False, False)

data Tok (n :: Nat) where
  MkTok :: Int -> Tok n

-- 1. Disjoint nested retained patterns before a linear Fin argument.
pickTwo :: forall a. foreach (xs :: [a]) -> Fin (len xs) %1 -> a
pickTwo (x : []) FZ = x
pickTwo (_ : (y : _)) (FS FZ) = y

-- 2. Grouped identical nested patterns + disjoint nested pattern before %1.
pickTwoGrouped :: forall a. foreach (xs :: [a]) -> Fin (len xs) %1 -> a
pickTwoGrouped (x : []) FZ = x
pickTwoGrouped (x : (_ : _)) FZ = x
pickTwoGrouped (_ : (y : _)) (FS FZ) = y

-- 3. Left-to-right disjoint nested pair patterns before a dependent linear GADT.
pickPair1 :: foreach (p :: (Bool, Bool)) -> DTok p %1 -> Int
pickPair1 (True, True)  (DTokTT k) = k + 1
pickPair1 (True, False) (DTokTF k) = k + 2
pickPair1 (False, True) (DTokFT k) = k + 3
pickPair1 (False, False) (DTokFF k) = k + 4

pickPair2 :: foreach (p :: (Bool, Bool)) -> DTok p %1 -> Int
pickPair2 (_, True)  (DTokTT k) = k + 10
pickPair2 (_, True)  (DTokFT k) = k + 11
pickPair2 (_, False) (DTokTF k) = k + 20
pickPair2 (_, False) (DTokFF k) = k + 21

-- 4. Grouped nested retained patterns followed by two linear arguments (LamCases).
pickTwoLin :: forall a. foreach (xs :: [a]) -> Fin (len xs) %1 -> Tok (len xs) %1 -> (a, Int)
pickTwoLin (x : []) FZ (MkTok k) = (x, k)
pickTwoLin (x : (_ : _)) FZ (MkTok k) = (x, k + 100)
pickTwoLin (_ : (y : _)) (FS FZ) (MkTok k) = (y, k + 200)

-- 5. Interleaved constructor rows (grouped across a disjoint row).
pickInterleaved :: forall a. foreach (xs :: [a]) -> Fin (len xs) %1 -> a
pickInterleaved (x : (_ : _)) FZ = x
pickInterleaved (x : []) FZ = x
pickInterleaved (_ : (y : _)) (FS FZ) = y

main :: IO ()
main = do
  print (pickTwo [10 :: Int] FZ, pickTwo [10 :: Int, 20] (FS FZ))
  print (pickTwoGrouped [1 :: Int] FZ, pickTwoGrouped [1 :: Int, 2] FZ, pickTwoGrouped [1 :: Int, 2] (FS FZ))
  print (pickPair1 (True, True) (DTokTT 5), pickPair1 (True, False) (DTokTF 5),
         pickPair1 (False, True) (DTokFT 5), pickPair1 (False, False) (DTokFF 5))
  print (pickPair2 (True, True) (DTokTT 5), pickPair2 (False, True) (DTokFT 5),
         pickPair2 (True, False) (DTokTF 5), pickPair2 (False, False) (DTokFF 5))
  print (pickTwoLin ['a'] FZ (MkTok 3), pickTwoLin ['a', 'b'] FZ (MkTok 3), pickTwoLin ['a', 'b'] (FS FZ) (MkTok 3))
  print (pickInterleaved [7 :: Int] FZ, pickInterleaved [7 :: Int, 8] FZ, pickInterleaved [7 :: Int, 8] (FS FZ))
