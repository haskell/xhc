{-# LANGUAGE DependentTypes #-}
-- Dependent records with non-Type lifted data-kinded datatype parameters.
module Main where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))

data Nat = Z | S Nat
  deriving (Eq, Show)

plus :: Nat -> Nat -> Nat
plus Z m = m
plus (S n) m = S (plus n m)

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

sumVec :: Vec n Int -> Int
sumVec VNil = 0
sumVec (VCons x xs) = x + sumVec xs

-- 1. Basic dependent record with a Nat parameter.
data M (m :: Nat) = MkM { len :: Nat, vec :: Vec len Int }

-- 2. Dependent record whose payload mentions both the Nat parameter and the witness.
data MPlus (m :: Nat) = MkMPlus { lenP :: Nat, vecP :: Vec (plus m lenP) Int }

-- 3. Strict dependent record with a Nat parameter.
data MStrict (m :: Nat) = MkMStrict { lenS :: Nat, vecS :: !(Vec lenS Int) }

-- Type-level projection via the promoted constructor and witness table.
lenPromotedEq :: len ('MkM @Z (S Z) (VCons (5 :: Int) VNil)) :~: S Z
lenPromotedEq = Refl

useM :: foreach (r :: M (S Z)) -> Vec (len r) Int
useM r = vec r

useMPlus :: foreach (m :: Nat) -> foreach (r :: MPlus m) -> Vec (plus m (lenP r)) Int
useMPlus _ r = vecP r

useMStrict :: foreach (r :: MStrict Z) -> Vec (lenS r) Int
useMStrict r = vecS r

main :: IO ()
main = do
  let r1 :: M (S Z)
      r1 = MkM (S (S Z)) (VCons 10 (VCons 20 VNil))
      r2 :: MPlus (S Z)
      r2 = MkMPlus (S Z) (VCons 3 (VCons 4 VNil))
      r3 :: MStrict Z
      r3 = MkMStrict (S Z) (VCons 77 VNil)
  case lenPromotedEq of
    Refl -> do
      print (len r1)
      print (sumVec (useM r1))
      print (lenP r2)
      print (sumVec (useMPlus (S Z) r2))
      print (lenS r3)
      print (sumVec (useMStrict r3))
