{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

module NativePatSynSourceLib
  ( Nat(..), SNat(..), Ex(..)
  , data Zero, data Succ, data Two, data One
  , data Weird, data IsZero, data IsEven, data MyJust
  , data OpaqueZero, data BangSucc, data NatBang, data PolyBang
  , data StrictS, data ClsZ, data PatEx, data BadView
  , IsZeroCls(..)
  , isZeroView (..), isEvenView (..), boomView (..)
  , fLib (..), fPriv (..), fWithheld
  , pLib0, pLibS, pPriv0
  ) where

import Data.Type.Equality ((:~:)(..))

data Nat = Z | S Nat deriving (Eq, Show)
data SNat = SZ | SS !Nat deriving Show
data Ex where
  MkEx :: Show a => a -> Ex

pattern Zero :: Nat
pattern Zero = Z

pattern Succ :: Nat -> Nat
pattern Succ n = S n

pattern Two :: Nat
pattern Two = Succ (Succ Zero)

pattern One :: Nat
pattern One <- S Z

pattern Weird :: Nat
pattern Weird <- Z where
  Weird = S Z

isZeroView :: Nat -> Bool
isZeroView Z     = True
isZeroView (S _) = False

pattern IsZero :: Nat
pattern IsZero <- (isZeroView -> True)

isEvenView :: Nat -> Bool
isEvenView Z         = True
isEvenView (S Z)     = False
isEvenView (S (S n)) = isEvenView n

pattern IsEven :: Nat
pattern IsEven <- (isEvenView -> True)

pattern MyJust :: a -> Maybe a
pattern MyJust x = Just x

pattern PrivZ :: Nat
pattern PrivZ = Z

pattern OpaqueZero :: Nat
pattern OpaqueZero = Z
{-# NOINLINE OpaqueZero #-}

pattern BangSucc :: Nat -> Nat
pattern BangSucc x <- S x where
  BangSucc !x = S x

pattern NatBang :: Nat -> Nat
pattern NatBang x <- S !x

pattern PolyBang :: a -> Maybe a
pattern PolyBang x <- Just !x

pattern StrictS :: Nat -> SNat
pattern StrictS x = SS x

class IsZeroCls a where
  isZeroCls :: a -> Bool

instance IsZeroCls Nat where
  isZeroCls Z     = True
  isZeroCls (S _) = False

pattern ClsZ :: IsZeroCls a => a
pattern ClsZ <- (isZeroCls -> True)

pattern PatEx :: () => Show a => a -> Ex
pattern PatEx x = MkEx x

boomView :: Nat -> Bool
boomView n = boomView n

pattern BadView :: Nat
pattern BadView <- (boomView -> True)

fLib :: Nat -> Nat
fLib Zero     = Weird
fLib (Succ n) = S (fLib n)

fPriv :: Nat -> Nat
fPriv PrivZ = S Z
fPriv (S n) = S (fPriv n)

fWithheld :: Nat -> Nat
fWithheld Zero  = Z
fWithheld (S n) = S n

pLib0 :: fLib Z :~: S Z
pLib0 = Refl

pLibS :: foreach (n :: Nat) -> fLib (S n) :~: S (fLib n)
pLibS _ = Refl

pPriv0 :: fPriv Z :~: S Z
pPriv0 = Refl
