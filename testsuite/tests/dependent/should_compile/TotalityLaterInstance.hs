{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- Imported declarations that are complete in their own module stay positive when
-- this module adds instances to the same families.
module TotalityLaterInstance where

import TotalityLaterInstanceDecls

type instance Elt Bool = Node -> Nat
type instance Size Bool = S Z

{-# TOTAL count #-}
count :: Node -> Nat
count Leaf       = Z
count (Node n m) = add n (count m)

{-# TOTAL add #-}
add :: Nat -> Nat -> Nat
add Z     n = n
add (S m) n = S (add m n)

{-# TOTAL sized #-}
sized :: Sized -> Nat
sized (Sized Tagged) = Z

-- The class is deferred in its own module. The instance is checked here.
instance Container Node where
  type Elem Node = Nat
  first Leaf       d = d
  first (Node n _) _ = n

{-# TOTAL firstOf #-}
firstOf :: Nat
firstOf = first (Node (S Z) Leaf) Z
