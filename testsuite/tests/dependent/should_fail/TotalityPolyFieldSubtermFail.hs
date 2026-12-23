{-# LANGUAGE DataKinds, DependentTypes, GADTs, RankNTypes, SizedTypes, TypeApplications #-}

module TotalityPolyFieldSubtermFail where

import Prelude ()

data N = Z | S N

data Tree (w :: N) where
  Leaf :: Tree w
  Node :: (forall a. Tree a) -> Tree w

data WrapId where
  WrapId :: (forall a. a -> a) -> WrapId

{-# COINDUCTIVE CoTree #-}
data CoTree (w :: N) where
  CoLeaf :: CoTree w
  CoNode :: (forall a. CoTree a) -> CoTree w

-- Polymorphic function field applied to a value argument must stay rejected.
{-# TOTAL badWrapId #-}
badWrapId :: WrapId -> N
badWrapId w@(WrapId f) = S (badWrapId (f @WrapId w))

-- Aliasing a polymorphic function field via type application must stay rejected.
{-# TOTAL badWrapIdLet #-}
badWrapIdLet :: WrapId -> N
badWrapIdLet w@(WrapId f) =
  let g = f @WrapId
  in S (badWrapIdLet (g w))

-- Non-decreasing recursion on the scrutinee itself must stay rejected.
{-# TOTAL badSame #-}
badSame :: Tree w -> N
badSame Leaf       = Z
badSame t@(Node _) = S (badSame t)

-- Rebuilding the matched constructor must stay rejected.
{-# TOTAL badRebuild #-}
badRebuild :: Tree w -> N
badRebuild Leaf     = Z
badRebuild (Node k) = S (badRebuild (Node k))

-- Recursion over a coinductive polymorphic field must stay rejected.
{-# TOTAL badCoind #-}
badCoind :: CoTree w -> N
badCoind CoLeaf     = Z
badCoind (CoNode k) = S (badCoind (k @Z))
