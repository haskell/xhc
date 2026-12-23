-- Keep worker/wrapper unfoldings out of the optimized interface.
{-# OPTIONS_GHC -fno-worker-wrapper #-}

module VisitProvider (N(..), visit, Tree(..), scan, localStep) where

data N = Z | S N

{-# NOINLINE visit #-}
visit :: (N -> N) -> N -> N
visit _ Z = Z
visit k (S n) = k n

-- A type-derived plan also permits the callback to use the second argument.
-- The body only supplies an element of the list in the third argument.
{-# NOINLINE scan #-}
scan :: (a -> Bool) -> a -> [a] -> Bool
scan _ _ [] = False
scan k _ (x : _) = k x

data Tree = Leaf | Branch [Tree]

localStep :: Tree -> Bool
localStep Leaf = True
localStep t@(Branch xs) = scan localStep t xs
