{-# LANGUAGE DependentTypes, StandaloneKindSignatures #-}
module LateConResultTyConProv where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))

data Nat = Z | S Nat

natValue :: Nat -> Int
natValue Z = 0
natValue (S n) = 1 + natValue n

data Fin (n :: Nat) where
  FZ :: forall n. Fin (S n)
  FS :: forall n. Fin n -> Fin (S n)

type AtM :: forall (n :: Nat) -> Maybe (Fin n) -> Type
data AtM n m where
  AtM :: foreach (n :: Nat) -> forall (i :: Fin n) -> AtM n (Just i)

type AtS :: forall (n :: Nat) -> Fin n -> Type
data AtS n i where
  AtS :: foreach (n :: Nat) -> forall (i :: Fin n) -> AtS (S n) (FS i)

type TagM :: forall (n :: Nat) -> Maybe (Fin n) -> Type
data TagM n m where
  TagJustZ :: forall n. TagM (S n) (Just (FZ @n))

type Triple :: forall (n :: Nat) (m :: Maybe (Fin n)) -> TagM n m -> Type
data Triple n m t where
  Triple :: foreach (n :: Nat) -> forall (i :: Fin n) (t :: TagM n (Just i)) -> Triple n (Just i) t

data IndexedMaybe (n :: Nat) (a :: Type) where
  IndexedMaybe :: foreach (n :: Nat) -> forall a. a -> IndexedMaybe n (Maybe a)

readAtM :: forall n (m :: Maybe (Fin n)). AtM n m -> (Int, Proxy m)
readAtM (AtM n j) = (natValue n, Proxy @(Just j))
{-# INLINE readAtM #-}

readAtMJust :: forall n (k :: Fin n). AtM n (Just k) -> (Int, Proxy k)
readAtMJust (AtM n j) = (natValue n, Proxy @j)

readAtS :: forall n (i :: Fin n). AtS n i -> (Int, Proxy i)
readAtS (AtS n j) = (natValue n, Proxy @(FS j))
{-# INLINE readAtS #-}

readTriple :: forall n (m :: Maybe (Fin n)) (t :: TagM n m). Triple n m t -> (Int, Proxy t)
readTriple (Triple n _ t) = (natValue n, Proxy @t)
{-# INLINE readTriple #-}

readIndexedMaybe :: forall n a. IndexedMaybe n (Maybe a) -> (Int, a)
readIndexedMaybe (IndexedMaybe n x) = (natValue n, x)
