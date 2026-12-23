{-# LANGUAGE DataKinds, DependentTypes, ExplicitNamespaces, GADTs, RankNTypes, TypeApplications #-}

module TotalityPolyFieldSubterm where

import Data.Kind (Type)

data N = Z | S N

{-# TOTAL add #-}
add :: N -> N -> N
add Z y     = y
add (S x) y = S (add x y)

data Tree (w :: N) where
  Leaf :: Tree w
  Node :: (forall a. Tree a) -> Tree w

data VisTree (w :: N) where
  VLeaf :: VisTree w
  VNode :: (forall (a :: N) -> VisTree a) -> VisTree w

data PlainTree where
  PLeaf :: PlainTree
  PNode :: (forall (a :: Type). PlainTree) -> PlainTree

data Outer where
  OLeaf :: Outer
  ONode :: (N -> Inner) -> Outer

data Inner where
  ILeaf :: Inner
  INode :: (forall (a :: N). Outer) -> Inner

-- Direct erased type application on a polymorphic subtree field.
{-# TOTAL size #-}
size :: Tree w -> N
size Leaf     = Z
size (Node k) = S (size (k @Z))

-- Instantiation at the caller's own type variable.
{-# TOTAL sizeAt #-}
sizeAt :: forall (w :: N). Tree w -> N
sizeAt Leaf     = Z
sizeAt (Node k) = S (sizeAt (k @w))

-- Nested pattern match scrutinizing k @Z directly.
{-# TOTAL deepSize #-}
deepSize :: Tree w -> N
deepSize Leaf     = Z
deepSize (Node k) = case k @Z of
  Leaf    -> S Z
  Node k2 -> S (S (deepSize (k2 @Z)))

-- Shared let-bound alias of k @Z.
{-# TOTAL letSize #-}
letSize :: Tree w -> N
letSize Leaf     = Z
letSize (Node k) =
  let y = k @Z
  in S (add (letSize y) (letSize y))

-- Size summary through helpers returning k @Z (result and product projection).
{-# TOTAL unwrap #-}
unwrap :: Tree w -> Tree Z
unwrap Leaf     = Leaf
unwrap (Node k) = k @Z

{-# TOTAL viaUnwrap #-}
viaUnwrap :: Tree w -> N
viaUnwrap Leaf     = Z
viaUnwrap (Node k) = S (viaUnwrap (unwrap (k @Z)))

{-# TOTAL splitPair #-}
splitPair :: Tree w -> (Tree Z, Tree Z)
splitPair Leaf     = (Leaf, Leaf)
splitPair (Node k) = (k @Z, k @Z)

{-# TOTAL viaPair #-}
viaPair :: Tree w -> N
viaPair Leaf     = Z
viaPair (Node k) = case splitPair (k @Z) of
  (l, _) -> S (viaPair l)

-- Visible erased forall quantifier.
{-# TOTAL visSize #-}
visSize :: VisTree w -> N
visSize VLeaf     = Z
visSize (VNode k) = S (visSize (k Z))

-- Unindexed datatype with a polymorphic field.
{-# TOTAL plainSize #-}
plainSize :: PlainTree -> N
plainSize PLeaf     = Z
plainSize (PNode k) = S (plainSize (k @N))

-- Polymorphic first-order field projected from a higher-order subterm value.
{-# TOTAL outerSize #-}
outerSize :: Outer -> N
outerSize OLeaf     = Z
outerSize (ONode f) = case f Z of
  ILeaf   -> S Z
  INode k -> S (S (outerSize (k @Z)))
