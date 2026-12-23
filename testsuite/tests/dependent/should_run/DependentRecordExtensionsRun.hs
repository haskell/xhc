{-# LANGUAGE GHC2024, DependentTypes, NoFieldSelectors, DuplicateRecordFields #-}
{-# LANGUAGE StrictData, LazyFieldAnnotations, OverloadedRecordDot, DeriveAnyClass #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))

data Nat = Z | S ~Nat

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: ~a -> ~(Vec n a) -> Vec (S n) a

vlen :: Vec n a -> Int
vlen VNil         = 0
vlen (VCons _ xs) = 1 + vlen xs

mapVec :: (a -> b) -> Vec n a -> Vec n b
mapVec _ VNil         = VNil
mapVec f (VCons x xs) = VCons (f x) (mapVec f xs)

class Tag a where
  tag :: a -> String
  tag _ = "tagged"

-- Dependent record with lazy fields under StrictData, NoFieldSelectors,
-- DuplicateRecordFields, and inline deriving anyclass.
data SizedA = MkSizedA
  { sLen :: ~Nat
  , sVec :: ~(Vec sLen Int)
  } deriving anyclass (Tag)

-- Second dependent record sharing field names sLen and sVec, with strict payload.
data SizedB = MkSizedB
  { sLen :: Nat
  , sVec :: Vec sLen Char
  } deriving anyclass (Tag)

-- Unique-field dependent record exercising record updates under NoFieldSelectors.
data SizedU = MkSizedU
  { uLen :: Nat
  , uVec :: Vec uLen Int
  } deriving anyclass (Tag)

type PromA = Proxy ('MkSizedA Z 'VNil :: SizedA)

promA :: PromA
promA = Proxy

main :: IO ()
main = do
  let a   = MkSizedA { sLen = S Z, sVec = VCons 10 VNil }
      b   = MkSizedB { sLen = S (S Z), sVec = VCons 'a' (VCons 'b' VNil) }
      u   = MkSizedU { uLen = S Z, uVec = VCons 1 VNil }
      u'  = u { uVec = mapVec (+ 1) u.uVec }
      u'' = u { uLen = Z, uVec = VNil }
  print (promA == Proxy, vlen a.sVec, vlen b.sVec, vlen u'.uVec, vlen u''.uVec, tag a, tag b, tag u'')
