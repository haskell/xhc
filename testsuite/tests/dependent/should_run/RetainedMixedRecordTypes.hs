{-# LANGUAGE DependentTypes #-}
module RetainedMixedRecordTypes where

data Nat = Z | S Nat
  deriving (Show)

data Vec (n :: Nat) where
  VNil :: Vec Z
  VCons :: Int -> Vec n -> Vec (S n)

sumVec :: Vec n -> Int
sumVec VNil = 0
sumVec (VCons n v) = n + sumVec v

data R = With { len :: Nat, payload :: Vec len } | Without { len :: Nat }
data RFirst = WithoutFirst { lenFirst :: Nat }
            | WithLast { lenFirst :: Nat, payloadFirst :: Vec lenFirst }

getPayload :: foreach (r :: R) -> Vec (len r)
getPayload r = payload r

getPayloadFirst :: foreach (r :: RFirst) -> Vec (lenFirst r)
getPayloadFirst r = payloadFirst r
