{-# LANGUAGE GHC2021, DependentTypes #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))
import GHC.Exists (data Pack)
import GHC.Sigma (Sigma(Pair))

data Nat = Z | S Nat
  deriving (Eq, Show)

{-# TOTAL plus #-}
plus :: Nat -> Nat -> Nat
plus Z     n = n
plus (S m) n = S (plus m n)

data Vec :: Nat -> Type -> Type where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

vlen :: foreach (n :: Nat) -> Vec n a -> Nat
vlen n v = case n of
  Z   -> Z
  S m -> case v of
    VCons _ xs -> S (vlen m xs)

data Sized = MkSized
  { sLen :: Nat
  , sVec :: Vec sLen Int
  }

sizedLen :: Sized -> Nat
sizedLen (MkSized n _) = n

packSome :: foreach (n :: Nat) -> Vec n Int -> (some (k :: Nat) | Vec k Int)
packSome n v = Pair n v

unSome :: (some (k :: Nat) | Vec k Int) -> Nat
unSome (Pair n _) = n

type HiddenVec = exists (k :: Nat). Vec k Int

packEx :: foreach (n :: Nat) -> Vec n Int -> HiddenVec
packEx _ v = Pack @_ v

class Meas a where
  meas :: a -> Nat

instance Meas Bool where
  meas False = Z
  meas True  = S Z

scopedMeas :: Meas a => foreach (x :: a) -> Proxy (meas x) -> Nat
scopedMeas x _ = meas x

inc :: Int -> Int
inc x = x + 1

type TypeIf :: Bool -> Nat
type TypeIf b = if b then S Z else Z

type TypeCase :: Nat -> Bool
type TypeCase n = case n of
  Z   -> True
  S _ -> False

type TypeLet :: Nat -> Nat
type TypeLet n = let m = S n in plus m Z

reqId :: forall a -> a -> a
reqId _ x = x

proofs :: ( plus (S Z) (S Z) :~: S (S Z)
          , inc 41 :~: 42
          , TypeIf True :~: S Z
          , TypeCase Z :~: True
          , TypeLet Z :~: S Z
          )
proofs = (Refl, Refl, Refl, Refl, Refl)

main :: IO ()
main = do
  let v = VCons 1 (VCons 2 VNil)
      s = MkSized (S (S Z)) v
      p = packSome (S (S Z)) v
      _e = packEx (S (S Z)) v
      _ = proofs
  print (vlen (S (S Z)) v)
  print (sizedLen s)
  print (unSome p)
  print (scopedMeas True (Proxy @(S Z)))
  print (reqId Int 9)
