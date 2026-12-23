{-# LANGUAGE GADTs, DataKinds, DependentTypes #-}
-- A call from a later top-level binding mentions the record col0 in a type
-- argument. SpecConstr must not put a specialisation with that type before
-- col0.
module Main where

data Nat = Z | S Nat

data Vec a (n :: Nat) where
  VNil  :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

data Cols = Cols
  { storedLength :: Nat
  , flags        :: Vec Bool storedLength
  }

mapVec :: (a -> b) -> Vec a n -> Vec b n
mapVec _ VNil = VNil
mapVec f (VCons x xs) = VCons (f x) (mapVec f xs)

len :: Vec a n -> Int
len VNil = 0
len (VCons _ xs) = 1 + len xs

-- A constructor argument at the indexed type.
countTrue :: Maybe Int -> Vec Bool n -> Int
countTrue m VNil = maybe 0 id m
countTrue m (VCons b xs) = countTrue (Just (maybe 0 id m + fromEnum b)) xs

col0 :: Cols
col0 = Cols (S (S Z)) (VCons True (VCons False VNil))

main = do
  print (len (mapVec not (flags col0)))
  print (countTrue Nothing (flags col0))
