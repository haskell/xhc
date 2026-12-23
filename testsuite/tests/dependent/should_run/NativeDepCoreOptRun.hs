{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeOperators #-}

module Main (main) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.Exts (Int(..))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     m = m
plus (S n) m = S (plus n m)

data Vec (a :: Type) (n :: Nat) where
  VNil  :: Vec a 'Z
  VCons :: a -> Vec a n -> Vec a ('S n)

data RVec (a :: Type) (n :: Nat) where
  RVNil  :: RVec a 'Z
  RVCons :: foreach (m :: Nat) -> a -> RVec a m -> RVec a ('S m)

{-# INLINE makePairVec #-}
makePairVec :: foreach (n :: Nat) -> a -> Vec a ('S n)
makePairVec Z     x = VCons x VNil
makePairVec (S k) x = VCons x (makePairVec k x)

plusZero :: foreach (n :: Nat) -> plus n 'Z :~: n
plusZero Z     = Refl
plusZero (S k) = case plusZero k of
  Refl -> Refl

repVec :: foreach (n :: Nat) -> a -> Vec a n
repVec Z     _ = VNil
repVec (S k) x = VCons x (repVec k x)

sumVec :: foreach (n :: Nat) -> Vec Int n -> Int
sumVec Z     VNil         = 0
sumVec (S k) (VCons x xs) = x + sumVec k xs

{-# NOINLINE headVecDep #-}
headVecDep :: forall a. foreach (n :: Nat) -> Vec a ('S n) -> a
headVecDep _ (VCons x _) = x

{-# NOINLINE loopDeadIdx #-}
loopDeadIdx :: foreach (n :: Nat) -> Vec Int n -> Int -> Int
loopDeadIdx n v k
  | k <= 0    = 0
  | otherwise = 1 + loopDeadIdx n v (k - 1)

{-# NOINLINE loopGrow #-}
loopGrow :: foreach (n :: Nat) -> Vec Int n -> Int -> Int
loopGrow n v k
  | k <= 0    = case v of
                  VNil      -> 0
                  VCons x _ -> x
  | otherwise = loopGrow (S n) (VCons k v) (k - 1)

{-# NOINLINE loopRetainedVec #-}
loopRetainedVec :: foreach (n :: Nat) -> RVec Int n -> Int -> Int
loopRetainedVec _ RVNil           acc = acc
loopRetainedVec _ (RVCons k x xs) acc = loopRetainedVec k xs (acc + x)

{-# NOINLINE tailSumDep #-}
tailSumDep :: foreach (n :: Nat) -> Vec Int n -> Int
tailSumDep _ VNil         = 0
tailSumDep n (VCons x xs) = case n of
  S k -> x + sumVec k xs

data Tag (n :: Nat) where
  IsZ :: Tag 'Z
  IsS :: Tag ('S m)

-- Regression control: FloatOut must not hoist a pruned S-only branch above
-- the GADT match on Tag n (which would crash on boom Z IsZ 99).
{-# NOINLINE boom #-}
boom :: foreach (n :: Nat) -> Tag n -> Int -> Int
boom n t x = case t of
  IsZ -> x
  IsS -> case n of
    Z   -> 0
    S k -> case k of
      Z   -> x + 1
      S _ -> x + 2

data Box = MkBox Int

boxRefl :: foreach (b :: Box) -> b :~: b
boxRefl (MkBox _) = Refl
{-# INLINE boxRefl #-}

{-# NOINLINE boxUnlifted #-}
boxUnlifted :: Int -> Int
boxUnlifted n =
  let m = n + 1
  in case m of
       I# x# ->
         let b = MkBox (I# x#)
         in case boxRefl b of
              Refl -> I# x#

main :: IO ()
main = do
  let n2 = S (S Z)
      n3 = S n2
  print (sumVec (S n2) (makePairVec n2 4))
  print (case plusZero n3 of Refl -> sumVec n3 (repVec n3 5))
  print (headVecDep (S Z) (VCons 7 (VCons 9 VNil)))
  print (loopDeadIdx n2 (VCons 10 (VCons 20 VNil)) 5)
  print (loopGrow Z VNil 4)
  print (loopRetainedVec n2 (RVCons (S Z) 10 (RVCons Z 20 RVNil)) 0)
  print (tailSumDep Z VNil)
  print (tailSumDep n2 (VCons 10 (VCons 20 VNil)))
  print (boom Z IsZ 99)
  print (boom (S Z) IsS 99)
  print (boom n2 IsS 99)
  print (boxUnlifted 41)
