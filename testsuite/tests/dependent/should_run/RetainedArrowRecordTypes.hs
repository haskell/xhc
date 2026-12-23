{-# LANGUAGE DependentTypes #-}
module RetainedArrowRecordTypes where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat
  deriving (Show)

data Vec (n :: Nat) where
  VNil :: Vec Z
  VCons :: Int -> Vec n -> Vec (S n)

sumVec :: Vec n -> Int
sumVec VNil = 0
sumVec (VCons n v) = n + sumVec v

data M (f :: Type -> Type) = MkM { len :: Nat, vec :: f (Vec len) }

data SMap (f :: Type -> Type) = MkSMap { lenS :: Nat, vecS :: !(f (Vec lenS)) }

use :: forall (f :: Type -> Type). foreach (r :: M f) -> f (Vec (len r))
use r = vec r

useS :: forall (f :: Type -> Type). foreach (r :: SMap f) -> f (Vec (lenS r))
useS r = vecS r

lenPromotedEq :: len ('MkM @Maybe (S Z) (Just (VCons (5 :: Int) VNil))) :~: S Z
lenPromotedEq = Refl

-- A consumer must also accept the lifted data-kinded parameter.
data Sized (m :: Nat) = MkSized { lenN :: Nat, vecN :: Vec lenN }

useN :: foreach (m :: Nat) -> foreach (r :: Sized m) -> Vec (lenN r)
useN _ r = vecN r
