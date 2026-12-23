{-# LANGUAGE DataKinds, DependentTypes #-}
-- Provider module exporting only the types (bodies withheld) of a type-valued
-- function and a polymorphic function over an indexed argument.
module TotalityEmptyFamilyPosAttackA
  ( N (..)
  , F (..)
  , badTypeFun
  , badUninterpFun
  ) where

import Data.Kind (Type)

data N = Z | S N

data F (n :: N) where
  FZ :: F ('S n)
  FS :: F n -> F ('S n)

badTypeFun :: Bool -> Type
badTypeFun True  = Int
badTypeFun False = Bool

badUninterpFun :: forall {n :: N} {a}. a -> F n -> a
badUninterpFun x _ = x
