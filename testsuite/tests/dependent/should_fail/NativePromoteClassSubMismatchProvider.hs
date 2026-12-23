{-# LANGUAGE DependentTypes, FlexibleInstances, NoListTuplePuns #-}
module NativePromoteClassSubMismatchProvider
  ( Nat (..)
  , Vec (..)
  , Size (..)
  , SubSize (..)
  , acceptSub
  ) where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

class Size a where
  size :: a -> Nat

class Size a => SubSize a where
  subTag :: a -> Nat

instance {-# OVERLAPPABLE #-} Size a where
  size _ = S Z

instance SubSize a where
  subTag _ = Z

acceptSub :: forall a. SubSize a => foreach (x :: a) -> Vec (size x) Char -> Int
acceptSub _ _ = 0
