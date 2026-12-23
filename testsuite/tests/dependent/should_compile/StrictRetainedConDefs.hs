{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
module StrictRetainedConDefs
  ( Nat (..)
  , Vec (..)
  , StrictNode (..)
  , StrictTree (..)
  , nodeHead
  , treeSize
  ) where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec (a :: Type) (n :: Nat) where
  VNil :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

data StrictNode a where
  MkStrictNode :: foreach (n :: Nat) -> !a -> !(Vec a n) -> StrictNode a

data StrictTree a where
  SLeaf :: StrictTree a
  SBranch :: foreach (n :: Nat) -> (n ~ n) => !a -> !(StrictTree a) -> !(StrictTree a) -> StrictTree a

nodeHead :: StrictNode a -> a
nodeHead (MkStrictNode _ x _) = x

treeSize :: StrictTree a -> Int
treeSize SLeaf = 0
treeSize (SBranch _ _ l r) = 1 + treeSize l + treeSize r
