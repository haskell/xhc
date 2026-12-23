{-# LANGUAGE GHC2024, DependentTypes, StrictData, LazyFieldAnnotations #-}
module Main where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))

data Nat = Z | S ~Nat

plus :: Nat -> Nat -> Nat
plus Z     m = m
plus (S n) m = S (plus n m)

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: ~a -> ~(Vec n a) -> Vec (S n) a

data Box where
  MkBox :: foreach (n :: Nat) -> ~(Vec n Int) -> Box

data Cmp (m :: Nat) (n :: Nat) where
  LTNat :: foreach (z :: Nat) -> (n ~ plus m (S z)) => Cmp m n

data CmpA (m :: Nat) (n :: Nat) where
  LTNatA :: foreach (z :: Nat) -> CmpA m (plus m (S z))

data StrictPayload where
  MkStrictPayload :: foreach (n :: Nat) -> Int -> StrictPayload

type PBox  = Proxy ('MkBox Z 'VNil :: Box)
type PCmp  = Proxy ('LTNat Z :: Cmp Z (S Z))
type PCmpA = Proxy ('LTNatA Z :: CmpA Z (S Z))

mkLazyBox :: foreach (n :: Nat) -> Vec n Int -> Box
mkLazyBox n v = MkBox n v
{-# NOINLINE mkLazyBox #-}

pBox :: PBox
pBox = Proxy

pCmp :: PCmp
pCmp = Proxy

pCmpA :: PCmpA
pCmpA = Proxy

main :: IO ()
main = do
  let n :: Nat
      n = error "lazy witness"
  print (pBox == Proxy, pCmp == Proxy, pCmpA == Proxy)
  print (mkLazyBox n (error "lazy payload") `seq` True)
  r <- try (evaluate (MkStrictPayload Z (error "strict payload")))
         :: IO (Either ErrorCall StrictPayload)
  print (either (const True) (const False) r)
