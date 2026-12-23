{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -fwrite-totality #-}
module InductionTree (Tree(..), Nat(..), mirror(..), size(..), plus(..)) where

data Tree a = Leaf a | Fork (Tree a) (Tree a)
data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     y = y
plus (S x) y = S (plus x y)

mirror :: Tree a -> Tree a
mirror (Leaf x)   = Leaf x
mirror (Fork l r) = Fork (mirror r) (mirror l)

size :: Tree a -> Nat
size (Leaf _)   = S Z
size (Fork l r) = S (plus (size l) (size r))
