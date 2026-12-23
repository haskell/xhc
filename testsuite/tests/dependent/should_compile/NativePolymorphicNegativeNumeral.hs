{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NegativeLiterals #-}
module NativePolymorphicNegativeNumeral where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:))
import NativePolymorphicNegativeNumeralProvider

int :: Proxy (-3 :: Int)
int = negative @Int

integer :: Proxy (-3 :: Integer)
integer = negative @Integer

wrapInt :: Proxy (9223372036854775807 :: Int)
wrapInt = negativeLarge @Int

largeInteger :: Proxy (-9223372036854775809 :: Integer)
largeInteger = negativeLarge @Integer

proof :: (-3 :: Int) :~: (-3 :: Int)
proof = reflexive @Int

scopedRelay :: forall a. Num a => foreach (_x :: Bool) -> Proxy (-3 :: a)
scopedRelay x = scopedNegative @a x
