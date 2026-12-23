{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
-- Regression test: SelCo through SubCo and CorePrep eta expansion of
-- cast-wrapped lambdas under -O2 -ferase-total-proofs.
module CoreToStgEtaCastDepFun where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z m = m
plus (S n) m = S (plus n m)

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

{-# TOTAL plusZeroR #-}
plusZeroR :: foreach (n :: Nat) -> plus n Z :~: n
plusZeroR Z = Refl
plusZeroR (S n) = case plusZeroR n of Refl -> Refl

type family WrapFun (k :: Nat) :: Type where
  WrapFun k = foreach (m :: Nat) -> Vec (plus m k) Int -> Int -> Int

{-# NOINLINE fallback #-}
fallback :: foreach (m :: Nat) -> Vec m Int -> Int -> Int
fallback Z VNil acc = acc
fallback (S m) (VCons x xs) acc = fallback m xs (acc + x)

-- Returning a cast-wrapped foreach lambda in one branch and a saturated
-- helper in another exercises SelCo through SubCo on FunCo/DepFunCo under
-- -O2 -ferase-total-proofs.
dispatchErased :: Bool -> foreach (n :: Nat) -> WrapFun Z
dispatchErased True n =
  case plusZeroR n of
    Refl -> \m xs acc -> case plusZeroR m of
      Refl -> fallback m xs (acc + 1)
dispatchErased False _ = \m xs acc -> case plusZeroR m of
  Refl -> fallback m xs acc

-- An abstract family equality on a retained function type prevents
-- pushMCoArg from pushing the cast through a lambda during eta expansion.
type family OpaqueFun (a :: Type) :: Type

data FunWitness (a :: Type) where
  FunWitness :: (OpaqueFun a ~ (foreach (n :: Nat) -> Vec n Int -> Int -> Int)) => FunWitness a

{-# NOINLINE opaqueHelper #-}
opaqueHelper :: FunWitness a -> OpaqueFun a
opaqueHelper FunWitness = fallback

dispatchOpaque :: forall a. Bool -> FunWitness a -> foreach (n :: Nat) -> Vec n Int -> Int -> Int
dispatchOpaque True FunWitness =
  let g :: foreach (n :: Nat) -> Vec n Int -> Int -> Int
      g = \n xs acc -> fallback n xs (acc + 2)
      f :: OpaqueFun a
      f = g
  in f
dispatchOpaque False w@FunWitness = opaqueHelper w
