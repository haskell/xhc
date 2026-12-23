{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeOperators #-}
module UnpackRetainedConDefs where

import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

natToInt :: Nat -> Int
natToInt Z     = 0
natToInt (S n) = 1 + natToInt n

newtype Tag = Tag Int

data PrefixUnpack where
  MkPrefixUnpack :: {-# UNPACK #-} !Int -> foreach (n :: Nat) -> Proxy n -> PrefixUnpack

data SuffixUnpack where
  MkSuffixUnpack
    :: foreach (n :: Nat)
    -> {-# UNPACK #-} !()
    -> {-# UNPACK #-} !Int
    -> {-# UNPACK #-} !(Int, Int)
    -> Proxy n
    -> SuffixUnpack

data AutoStrictUnpack where
  MkAutoStrictUnpack :: foreach (n :: Nat) -> !Int -> Proxy n -> AutoStrictUnpack

data NewtypeUnpack where
  MkNewtypeUnpack :: foreach (n :: Nat) -> {-# UNPACK #-} !Tag -> Proxy n -> NewtypeUnpack

data IndexedUnpack (n :: Nat) where
  MkIndexedUnpack
    :: foreach (n :: Nat)
    -> {-# UNPACK #-} !()
    -> {-# UNPACK #-} !Int
    -> {-# UNPACK #-} !(Int, Int)
    -> IndexedUnpack n

data TeleUnpack where
  MkTeleUnpack
    :: foreach (n :: Nat)
    -> {-# UNPACK #-} !()
    -> {-# UNPACK #-} !Int
    -> forall k. (k ~ n) => Proxy k
    -> TeleUnpack

data ExCtxUnpack where
  MkExCtxUnpack :: forall a. Show a => foreach (n :: Nat) -> {-# UNPACK #-} !Int -> a -> ExCtxUnpack

data CountedPayload (n :: Nat) = CountedPayload {-# UNPACK #-} !Int

data Field (b :: Bool) where
  WhenTrue :: Int -> Field True
  WhenFalse :: Int -> Field False

data Payload (b :: Bool) = Payload (Field b) Int

data IndexedPayload where
  PackedPayload :: foreach (b :: Bool) -> {-# UNPACK #-} !(Payload b) -> IndexedPayload

data ProofField a b where
  ProofField :: foreach (n :: Nat) -> {-# UNPACK #-} !(a :~: b) -> Proxy n -> a -> ProofField a b

{-# NOINLINE withProof #-}
withProof :: a -> ProofField a a
withProof x = ProofField Z Refl Proxy x

fieldValue :: foreach (b :: Bool) -> Field b -> Int
fieldValue True (WhenTrue n) = n
fieldValue False (WhenFalse n) = -n

data OptionalCount where
  WithCount :: foreach (n :: Nat) -> {-# UNPACK #-} !(CountedPayload n) -> OptionalCount
  NoCount :: foreach (n :: Nat) -> OptionalCount

data BoxedCount where
  BoxedCount :: foreach (n :: Nat) -> {-# NOUNPACK #-} !(CountedPayload n) -> BoxedCount

{-# NOINLINE payloadCount #-}
payloadCount :: forall n. CountedPayload n -> Int
payloadCount (CountedPayload count) = count

evalPrefix :: PrefixUnpack -> Int
evalPrefix (MkPrefixUnpack x n Proxy) = x + natToInt n

evalSuffix :: SuffixUnpack -> Int
evalSuffix (MkSuffixUnpack n () x (a, b) Proxy) = natToInt n + x + a + b

evalAuto :: AutoStrictUnpack -> Int
evalAuto (MkAutoStrictUnpack n x Proxy) = natToInt n + x

evalNewtype :: NewtypeUnpack -> Int
evalNewtype (MkNewtypeUnpack n (Tag x) Proxy) = natToInt n + x

evalIndexed :: IndexedUnpack n -> Int
evalIndexed (MkIndexedUnpack n () x (a, b)) = natToInt n + x + a + b

evalTele :: TeleUnpack -> Int
evalTele (MkTeleUnpack n () x Proxy) = natToInt n + x

evalExCtx :: ExCtxUnpack -> String
evalExCtx (MkExCtxUnpack n x v) = show (natToInt n + x) ++ ":" ++ show v
