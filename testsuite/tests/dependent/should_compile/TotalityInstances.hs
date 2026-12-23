{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}

-- Total class instances, parameterized instances, mutual methods, superclasses,
-- default methods, and RequiredTypeArguments method calls.
module TotalityInstances where

import Data.Kind (Type)

data Nat = Z | S Nat
data List a = Nil | Cons a (List a)

plus :: Nat -> Nat -> Nat
plus Z     y = y
plus (S x) y = S (plus x y)

class Size a where
  sz :: a -> Nat

instance Size Nat where
  sz Z     = Z
  sz (S n) = S (sz n)

instance Size a => Size (List a) where
  sz Nil         = Z
  sz (Cons x xs) = plus (sz x) (sz xs)

class Parity a where
  isEv :: a -> Bool
  isOd :: a -> Bool

instance Parity Nat where
  isEv Z     = True
  isEv (S n) = isOd n
  isOd Z     = False
  isOd (S n) = isEv n

class Size a => Size2 a where
  sz2 :: a -> Nat
  sz2 x = plus (sz x) (sz x)

instance Size2 Nat
instance Size a => Size2 (List a)

class MyEq a where
  meq :: a -> a -> Bool
  meq x y = case mneq x y of
    True  -> False
    False -> True
  mneq :: a -> a -> Bool
  mneq x y = case meq x y of
    True  -> False
    False -> True

instance MyEq Nat where
  meq Z     Z     = True
  meq (S x) (S y) = meq x y
  meq _     _     = False

-- A multi-method instance with one total method and one partial method.
class PairOp a where
  goodOp :: a -> Nat
  badOp  :: a -> Nat

instance PairOp Nat where
  goodOp n = n
  badOp  _ = error "partial"

-- RequiredTypeArguments eta-reduced class selector.
class KnownN (n :: Nat) where
  nVal :: Nat

instance KnownN Z where
  nVal = Z

instance KnownN n => KnownN (S n) where
  nVal = S (nVal @n)

getN :: forall n -> KnownN n => Nat
getN (type n) = nVal @n

-- Higher-kinded size-indexed class.
data SNat (n :: Nat) where
  SZ :: SNat Z
  SS :: SNat n -> SNat (S n)

class Measured (f :: Nat -> Type) where
  measure :: forall n. f n -> SNat n

data Elem (a :: Type) (n :: Nat) where
  MkElem :: a -> Elem a (S Z)

instance Measured (Elem a) where
  measure (MkElem _) = SS SZ

data Box (f :: Nat -> Type) (n :: Nat) where
  MkBox :: f n -> Box f n

instance Measured f => Measured (Box f) where
  measure (MkBox x) = measure x

useAll :: List Nat -> Nat -> Box (Elem Nat) (S Z) -> Bool
useAll xs n b = case plus (sz xs) (plus (sz2 xs) (plus (sz2 n) (plus (goodOp n) (getN (S Z))))) of
  Z   -> isEv n
  S _ -> case measure b of
    SS SZ -> mneq n n
