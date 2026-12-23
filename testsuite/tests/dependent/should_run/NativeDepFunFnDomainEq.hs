{-# LANGUAGE DataKinds, DependentTypes, GADTs, PolyKinds, ScopedTypeVariables, TypeFamilies, TypeOperators #-}
module Main where

import Data.Kind (Type)

data Nat = Z | S Nat deriving (Show)

type family Id (a :: Type) :: Type where
  Id a = a

data Proxy' (x :: k) = MkProxy'

-- Bare binder occurrence with family-equal function domain.
bareUse :: (foreach (g :: Nat -> Id Nat) -> Proxy' g -> Int)
        -> (foreach (g :: Nat -> Nat) -> Proxy' g -> Int)
bareUse h = h

-- Reverse direction.
bareUseRev :: (foreach (g :: Nat -> Nat) -> Proxy' g -> Int)
           -> (foreach (g :: Nat -> Id Nat) -> Proxy' g -> Int)
bareUseRev h = h

-- Applied binder occurrence with family-equal function domain.
appUse :: (foreach (g :: Nat -> Id Nat) -> Proxy' (g Z) -> Int)
       -> (foreach (g :: Nat -> Nat) -> Proxy' (g Z) -> Int)
appUse h = h

-- Family in both argument and result positions of the function domain.
argFamUse :: (foreach (g :: Id Nat -> Id Nat) -> Proxy' (g Z) -> Int)
          -> (foreach (g :: Nat -> Nat) -> Proxy' (g Z) -> Int)
argFamUse h = h

-- Curried function domain.
curriedUse :: (foreach (g :: Nat -> Nat -> Id Nat) -> Proxy' g -> Int)
           -> (foreach (g :: Nat -> Nat -> Nat) -> Proxy' g -> Int)
curriedUse h = h

-- Vacuous DepFunTy to ordinary FunTy with family-equal function domain.
vacuousFn :: (foreach (g :: Nat -> Id Nat) -> Int)
          -> ((Nat -> Nat) -> Int)
vacuousFn h = h

-- Given equality equating a polymorphic function domain.
givenFn :: forall a. (a ~ Nat)
        => (foreach (g :: a -> Id a) -> Proxy' g -> Int)
        -> (foreach (g :: Nat -> Nat) -> Proxy' g -> Int)
givenFn h = h

-- Given equality with applied binder occurrence.
givenAppFn :: forall a. (a ~ Nat)
           => (foreach (g :: Nat -> Id a) -> Proxy' (g Z) -> Int)
           -> (foreach (g :: Nat -> Nat) -> Proxy' (g Z) -> Int)
givenAppFn h = h

natToInt :: Nat -> Int
natToInt Z = 0
natToInt (S n) = 1 + natToInt n

useBare :: foreach (g :: Nat -> Id Nat) -> Proxy' g -> Int
useBare g MkProxy' = natToInt (g (S Z))

useApp :: foreach (g :: Nat -> Id Nat) -> Proxy' (g Z) -> Int
useApp g MkProxy' = natToInt (g (S (S Z)))

useArgFam :: foreach (g :: Id Nat -> Id Nat) -> Proxy' (g Z) -> Int
useArgFam g MkProxy' = natToInt (g (S Z))

useCurried :: foreach (g :: Nat -> Nat -> Id Nat) -> Proxy' g -> Int
useCurried g MkProxy' = natToInt (g (S Z) (S (S Z)))

useVac :: foreach (g :: Nat -> Id Nat) -> Int
useVac g = natToInt (g Z)

useGiven :: forall a. (a ~ Nat) => foreach (g :: a -> Id a) -> Proxy' g -> Int
useGiven g MkProxy' = natToInt (g (S Z))

useGivenApp :: forall a. (a ~ Nat) => foreach (g :: Nat -> Id a) -> Proxy' (g Z) -> Int
useGivenApp g MkProxy' = natToInt (g (S (S Z)))

add :: Nat -> Nat -> Nat
add Z m = m
add (S n) m = S (add n m)

main :: IO ()
main = do
  let f :: Nat -> Nat
      f n = S n
      g2 :: Nat -> Nat -> Nat
      g2 = add
  print (bareUse useBare f MkProxy')
  print (bareUseRev (bareUse useBare) f MkProxy')
  print (appUse useApp f MkProxy')
  print (argFamUse useArgFam f MkProxy')
  print (curriedUse useCurried g2 MkProxy')
  print (vacuousFn useVac f)
  print (givenFn @Nat useGiven f MkProxy')
  print (givenAppFn @Nat useGivenApp f MkProxy')
