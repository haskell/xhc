{-# LANGUAGE DependentTypes, TypeFamilies #-}

-- Structural recursion under equality constraints must be verified total
-- because the checker peels value parameters past equality-evidence bindings.
module TotalityEqConstraintRec where

data Tree = Leaf | Node Tree Tree

data IntTree = ILeaf | INode IntTree Int IntTree

data Nat = Z | S Nat

data BTree (lo :: Nat) where
  BLeaf :: BTree lo
  BNode :: forall {lo :: Nat}. BTree lo -> BTree ('S lo) -> BTree lo

type family IsTrue (b :: Bool) :: Bool where
  IsTrue b = b

type family AlwaysTrue (n :: Nat) :: Bool where
  AlwaysTrue 'Z     = 'True
  AlwaysTrue ('S n) = AlwaysTrue n

{-# TOTAL allLeavesEq #-}
allLeavesEq :: forall a. (a ~ Bool) => Tree -> a
allLeavesEq Leaf       = True
allLeavesEq (Node l r) = allLeavesEq l && allLeavesEq r

{-# TOTAL insFixed #-}
insFixed :: forall (b :: Bool). (IsTrue b ~ 'True) => Tree -> Tree
insFixed Leaf       = Leaf
insFixed (Node l r) = Node (insFixed @b l) (insFixed @b r)

{-# TOTAL insIndexed #-}
insIndexed :: forall (lo :: Nat). (AlwaysTrue lo ~ 'True) => BTree lo -> BTree lo
insIndexed BLeaf       = BLeaf
insIndexed (BNode l r) = BNode (insIndexed l) (insIndexed r)

{-# TOTAL insOrdEq #-}
insOrdEq :: forall a. (Ord a, a ~ Int) => a -> IntTree -> IntTree
insOrdEq _ ILeaf = ILeaf
insOrdEq q (INode l k r)
  | q == k    = INode l k r
  | q < k     = INode (insOrdEq q l) k r
  | otherwise = INode l k (insOrdEq q r)

{-# TOTAL localEqRec #-}
localEqRec :: Tree -> Bool
localEqRec = go @Bool
  where
    go :: forall a. (a ~ Bool) => Tree -> a
    go Leaf       = True
    go (Node l r) = go l && go r
