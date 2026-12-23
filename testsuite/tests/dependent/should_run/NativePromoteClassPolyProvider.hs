{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, MultiParamTypeClasses, NoListTuplePuns, ScopedTypeVariables #-}
module NativePromoteClassPolyProvider
  ( Nat (..)
  , plus (..)
  , Vec (..)
  , vlen
  , Size (..)
  , Measure (..)
  , SubMeasure (..)
  , TagOne (..)
  , TagTwo (..)
  , g
  , f
  , fInfer
  , fSub
  , wrapMulti
  , wrapSubMulti
  ) where

import Data.Kind (Type)
import GHC.Tuple (Tuple2)
import GHC.Types (List)

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     n = n
plus (S m) n = S (plus m n)

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vlen :: Vec n a -> Int
vlen VNil      = 0
vlen (_ :> xs) = 1 + vlen xs

class Size a where
  size :: a -> Nat

instance Size Bool where
  size True  = S Z
  size False = Z

instance Size (Maybe a) where
  size Nothing  = Z
  size (Just _) = S Z

instance Size a => Size (List a) where
  size []     = Z
  size (x:xs) = plus (size x) (size xs)

instance (Size a, Size b) => Size (Tuple2 a b) where
  size (x, y) = plus (size x) (size y)

g :: forall a. Size a => foreach (x :: a) -> Vec (size x) Char -> Int
g _ v = vlen v

class Measure m a where
  measure :: a -> Nat

class Measure m a => SubMeasure m a where
  subTag :: a -> Nat

data TagOne = TagOne
data TagTwo = TagTwo

instance Measure TagOne Bool where
  measure True  = S Z
  measure False = Z

instance Measure TagTwo Bool where
  measure True  = S (S Z)
  measure False = S Z

instance Measure m a => Measure m (List a) where
  measure []     = Z
  measure (x:xs) = plus (measure @m x) (measure @m xs)

instance SubMeasure TagOne Bool where
  subTag _ = S Z

f :: forall m a. Measure m a => foreach (x :: a) -> Vec (measure @m x) Char -> Int
f _ v = vlen v

fInfer :: forall m a. Measure m a => foreach (x :: a) -> Vec (measure x) Char -> Int
fInfer _ v = vlen v

fSub :: forall m a. SubMeasure m a => foreach (x :: a) -> Vec (measure @m x) Char -> Int
fSub _ v = vlen v

wrapMulti :: forall m a. Measure m a => foreach (x :: a) -> Vec (measure @m x) Char -> Int
wrapMulti x v = f @m x v

wrapSubMulti :: forall m a. SubMeasure m a => foreach (x :: a) -> Vec (measure @m x) Char -> Int
wrapSubMulti x v = f @m x v
