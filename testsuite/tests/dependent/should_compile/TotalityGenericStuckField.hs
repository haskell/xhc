{-# LANGUAGE DependentTypes, DeriveGeneric, TypeFamilies #-}
-- Rep has an equation with a stuck field in the imported module. The derived
-- instances of this module use other equations and stay total.
module TotalityGenericStuckField where

import GHC.Generics
import TotalityGenericStuckFieldProv

data Unit = Unit deriving Generic

data Tree a = Leaf | Node (Tree a) a (Tree a) deriving (Generic, Generic1)

{-# TOTAL unit #-}
unit :: Unit -> Unit
unit x = to (from x)

{-# TOTAL tree #-}
tree :: Tree a -> Tree a
tree t = to (from t)

{-# TOTAL tree1 #-}
tree1 :: Tree a -> Tree a
tree1 t = to1 (from1 t)

{-# TOTAL isLeaf #-}
isLeaf :: Tree a -> Bool
isLeaf t = case from t of
  M1 (L1 _) -> True
  M1 (R1 _) -> False

{-# TOTAL roundTrip #-}
roundTrip :: Generic a => a -> a
roundTrip x = to (from x)

{-# TOTAL closed #-}
closed :: Tree Unit
closed = roundTrip (Node Leaf (unit Unit) Leaf)
