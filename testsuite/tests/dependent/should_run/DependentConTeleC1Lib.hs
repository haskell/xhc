{-# LANGUAGE DependentTypes #-}
-- Library module for cross-module .hi round-trip testing of constructor
-- telescopes: prefix contexts and existentials with post-field telescopes,
-- post-field class constraints, and constructed indices.
module DependentConTeleC1Lib
  ( Nat(..)
  , toInt
  , Vec(..)
  , Tag(..)
  , Q(..)
  , Proxy(..)
  , TagLabel(..)
  , PrefCtx(..)
  , PrefEx(..)
  , PrefBoth(..)
  , PostClass(..)
  , PostDepClass(..)
  , PostMixed(..)
  , Ix(..)
  , IxReq(..)
  , IxEq(..)
  ) where

data Nat = Z | S Nat deriving Show

toInt :: Nat -> Int
toInt Z = 0
toInt (S n) = 1 + toInt n

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data Tag (n :: Nat) = MkTag

data Q (n :: Nat) (t :: Tag n) where
  MkQ :: Q n MkTag

class TagLabel (t :: Tag n) where
  tagLabel :: Proxy t -> String

data Proxy (a :: k) = Proxy

instance TagLabel (MkTag :: Tag Z) where
  tagLabel _ = "tag-Z"

instance TagLabel (MkTag :: Tag (S n)) where
  tagLabel _ = "tag-S"

-- Prefix class context combined with a post-field equality.
data PrefCtx a (m :: Nat) where
  MkPrefCtx :: Show a => foreach (n :: Nat) -> (m ~ S n) => a -> Vec m a -> PrefCtx a m

-- Prefix existential combined with a post-field equality.
data PrefEx (m :: Nat) where
  MkPrefEx :: forall (m :: Nat) (k :: Nat). foreach (n :: Nat) -> (m ~ k) => Vec k Int -> PrefEx m

-- Prefix existential and prefix class context combined with a post-field equality.
data PrefBoth (m :: Nat) where
  MkPrefBoth :: forall (m :: Nat) a. Show a => foreach (n :: Nat) -> (m ~ S n) => a -> PrefBoth m

-- Post-field class constraint.
data PostClass a where
  MkPostClass :: foreach (n :: Nat) -> Show a => a -> PostClass a

-- Post-field class constraint depending on a late type binder whose kind mentions the field.
data PostDepClass where
  MkPostDepClass :: foreach (n :: Nat) -> forall (t :: Tag n). TagLabel t => Q n t -> PostDepClass

-- Post-field class constraint mixed with a post-field equality and a late existential.
data PostMixed (m :: Nat) where
  MkPostMixed :: foreach (n :: Nat) -> forall b. (Show b, m ~ S n) => b -> Vec m Int -> PostMixed m

-- Constructed index passed to a field whose later type binder's kind mentions it.
data Ix where
  MkIx :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Ix

data IxReq where
  MkIxReq :: foreach (n :: Nat) -> forall (t :: Tag n) -> Q n t -> IxReq

data IxEq (m :: Nat) where
  MkIxEq :: foreach (n :: Nat) -> (m ~ S n) => forall (t :: Tag n). Q n t -> IxEq m
