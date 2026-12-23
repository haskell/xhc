{-# LANGUAGE DependentTypes, StandaloneKindSignatures #-}
module Main (main) where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))

data Nat = Z | S Nat

natValue :: Nat -> Int
natValue Z = 0
natValue (S n) = 1 + natValue n

data Fin (n :: Nat) where
  FZ :: forall n. Fin (S n)
  FS :: forall n. Fin n -> Fin (S n)

type Tag :: forall (n :: Nat) -> Fin n -> Type
data Tag n i where
  TagZ :: forall n. Tag (S n) (FZ @n)

type At :: forall (n :: Nat) -> Fin n -> Type
data At n i where
  At :: foreach (n :: Nat) -> forall (i :: Fin n) -> At n i

type AtBoxed :: forall (n :: Nat) -> Fin n -> Type
data AtBoxed n i where
  AtBoxed :: foreach (n :: Nat) -> Int -> forall (i :: Fin n) -> AtBoxed n i

type At3 :: forall (n :: Nat) -> forall (i :: Fin n) -> Tag n i -> Type
data At3 n i t where
  At3 :: foreach (n :: Nat) -> forall (i :: Fin n) -> forall (t :: Tag n i) -> At3 n i t

{-# NOINLINE sampleAt #-}
sampleAt :: At (S Z) (FZ @Z)
sampleAt = At (S Z) (type (FZ @Z))

{-# NOINLINE sampleAt2 #-}
sampleAt2 :: At (S (S Z)) (FS (FZ @Z))
sampleAt2 = At (S (S Z)) (type (FS (FZ @Z)))

{-# NOINLINE sampleAtBoxed #-}
sampleAtBoxed :: AtBoxed (S Z) (FZ @Z)
sampleAtBoxed = AtBoxed (S Z) 42 (type (FZ @Z))

{-# NOINLINE sampleAt3 #-}
sampleAt3 :: At3 (S Z) (FZ @Z) (TagZ @Z)
sampleAt3 = At3 (S Z) (type (FZ @Z)) (type (TagZ @Z))

readAt :: forall n (i :: Fin n). At n i -> (Int, Proxy i)
readAt (At n j) = (natValue n, Proxy @j)

readAtBoxed :: forall n (i :: Fin n). AtBoxed n i -> (Int, Int, Proxy i)
readAtBoxed (AtBoxed n k j) = (natValue n, k, Proxy @j)

readAt3 :: forall n (i :: Fin n) (t :: Tag n i). At3 n i t -> (Int, Proxy t)
readAt3 (At3 n _ t) = (natValue n, Proxy @t)

main :: IO ()
main = do
  print (fst (readAt sampleAt))
  print (fst (readAt sampleAt2))
  let (n, k, _) = readAtBoxed sampleAtBoxed
  print (n, k)
  print (fst (readAt3 sampleAt3))
