{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns -Werror=non-total #-}

-- Positive tests for unified internal SizeSummary inference in unsized totality:
-- 1. Result-size helpers: filter, take, drop, safeTail, minus, div2, divNat.
-- 2. Projection helpers: fst, snd, splitAt, split, mergesort, quicksort.
-- 3. Local letrec callback loops and Prelude combinators.
module TotalitySizeSummary where

import qualified GHC.List as GL
import Prelude (Bool (..), otherwise)
import qualified Prelude as P

type List a = [a]

data Nat = Z | S Nat

{-# TOTAL addNat #-}
addNat :: Nat -> Nat -> Nat
addNat Z     n = n
addNat (S m) n = S (addNat m n)

{-# TOTAL ltNat #-}
ltNat :: Nat -> Nat -> Bool
ltNat Z     (S _) = True
ltNat (S m) (S n) = ltNat m n
ltNat _     _     = False

{-# TOTAL leNat #-}
leNat :: Nat -> Nat -> Bool
leNat Z     _     = True
leNat (S _) Z     = False
leNat (S m) (S n) = leNat m n

{-# TOTAL appendL #-}
appendL :: List a -> List a -> List a
appendL []       ys = ys
appendL (x : xs) ys = x : appendL xs ys

{-# TOTAL minus #-}
minus :: Nat -> Nat -> Nat
minus Z     _     = Z
minus m     Z     = m
minus (S m) (S n) = minus m n

{-# TOTAL div2 #-}
div2 :: Nat -> Nat
div2 Z         = Z
div2 (S Z)     = Z
div2 (S (S n)) = S (div2 n)

{-# TOTAL divNat #-}
divNat :: Nat -> Nat -> Nat
divNat Z     _ = Z
divNat (S m) n = S (divNat (minus m n) n)

{-# TOTAL div2Loop #-}
div2Loop :: Nat -> Nat
div2Loop Z     = Z
div2Loop (S n) = S (div2Loop (div2 n))

{-# TOTAL myFilter #-}
myFilter :: (a -> Bool) -> List a -> List a
myFilter _ [] = []
myFilter p (x : xs)
  | p x       = x : myFilter p xs
  | otherwise = myFilter p xs

{-# TOTAL myTake #-}
myTake :: Nat -> List a -> List a
myTake Z     _        = []
myTake (S _) []       = []
myTake (S n) (x : xs) = x : myTake n xs

{-# TOTAL myDrop #-}
myDrop :: Nat -> List a -> List a
myDrop Z     xs       = xs
myDrop (S _) []       = []
myDrop (S n) (_ : xs) = myDrop n xs

{-# TOTAL safeTail #-}
safeTail :: List a -> List a
safeTail []       = []
safeTail (_ : xs) = xs

{-# TOTAL mySplitAt #-}
mySplitAt :: Nat -> List a -> (List a, List a)
mySplitAt Z     xs       = ([], xs)
mySplitAt (S _) []       = ([], [])
mySplitAt (S n) (x : xs) =
  let (ls, rs) = mySplitAt n xs
  in (x : ls, rs)

{-# TOTAL split #-}
split :: List a -> (List a, List a)
split []           = ([], [])
split [x]          = ([x], [])
split (x : y : zs) =
  let (ls, rs) = split zs
  in (x : ls, y : rs)

{-# TOTAL merge #-}
merge :: List Nat -> List Nat -> List Nat
merge []       ys       = ys
merge xs       []       = xs
merge (x : xs) (y : ys)
  | leNat x y = x : merge xs (y : ys)
  | otherwise = y : merge (x : xs) ys

{-# TOTAL mergesort #-}
mergesort :: List Nat -> List Nat
mergesort []           = []
mergesort [x]          = [x]
mergesort (x : y : zs) = case split zs of
  (ls, rs) -> merge (mergesort (x : ls)) (mergesort (y : rs))

{-# TOTAL mergesortLet #-}
mergesortLet :: List Nat -> List Nat
mergesortLet []           = []
mergesortLet [x]          = [x]
mergesortLet (x : y : zs) =
  let (ls, rs) = split zs
  in merge (mergesortLet (x : ls)) (mergesortLet (y : rs))

{-# TOTAL quicksort #-}
quicksort :: List Nat -> List Nat
quicksort []       = []
quicksort (p : xs) =
  appendL (quicksort (myFilter (\y -> ltNat y p) xs))
          (p : quicksort (myFilter (\y -> leNat p y) xs))

{-# TOTAL quicksortPrelude #-}
quicksortPrelude :: List Nat -> List Nat
quicksortPrelude []       = []
quicksortPrelude (p : xs) =
  appendL (quicksortPrelude (P.filter (\y -> ltNat y p) xs))
          (p : quicksortPrelude (P.filter (\y -> leNat p y) xs))

{-# TOTAL takeRec #-}
takeRec :: Nat -> List Nat -> Nat
takeRec _ []       = Z
takeRec k (x : xs) = addNat x (takeRec k (myTake k xs))

{-# TOTAL dropRec #-}
dropRec :: Nat -> List Nat -> Nat
dropRec _ []       = Z
dropRec k (x : xs) = addNat x (dropRec k (myDrop k xs))

{-# TOTAL tailRec #-}
tailRec :: List Nat -> Nat
tailRec []       = Z
tailRec (x : xs) = addNat x (tailRec (safeTail xs))

{-# TOTAL splitAtRec #-}
splitAtRec :: Nat -> List Nat -> Nat
splitAtRec _ []       = Z
splitAtRec k (x : xs) = case mySplitAt k xs of
  (ls, rs) -> addNat x (addNat (splitAtRec k ls) (splitAtRec k rs))

{-# TOTAL myFst #-}
myFst :: (a, b) -> a
myFst (x, _) = x

{-# TOTAL mySnd #-}
mySnd :: (a, b) -> b
mySnd (_, y) = y

data PairTree = PLeaf Nat | PNode (PairTree, PairTree)

{-# TOTAL pairTreeSum #-}
pairTreeSum :: PairTree -> Nat
pairTreeSum (PLeaf n) = n
pairTreeSum (PNode p) = addNat (pairTreeSum (myFst p)) (pairTreeSum (mySnd p))

{-# TOTAL pairTreeSumPrelude #-}
pairTreeSumPrelude :: PairTree -> Nat
pairTreeSumPrelude (PLeaf n) = n
pairTreeSumPrelude (PNode p) = addNat (pairTreeSumPrelude (P.fst p)) (pairTreeSumPrelude (P.snd p))

-- Local letrec callback loop and Prelude foldr/map.
{-# TOTAL localGoFoldr #-}
localGoFoldr :: (a -> b -> b) -> b -> List a -> b
localGoFoldr f z xs = go xs
  where
    go []       = z
    go (y : ys) = f y (go ys)

data Rose = RNode Nat (List Rose)

{-# TOTAL sumList #-}
sumList :: List Nat -> Nat
sumList []       = Z
sumList (x : xs) = addNat x (sumList xs)

{-# TOTAL roseSumLocalGo #-}
roseSumLocalGo :: Rose -> Nat
roseSumLocalGo (RNode x ts) = addNat x (localGoFoldr (\t acc -> addNat (roseSumLocalGo t) acc) Z ts)

{-# TOTAL roseSumPrelude #-}
roseSumPrelude :: Rose -> Nat
roseSumPrelude (RNode x ts) = addNat x (sumList (P.map roseSumPrelude ts))

{-# TOTAL roseSumListFoldr #-}
roseSumListFoldr :: Rose -> Nat
roseSumListFoldr (RNode x ts) = addNat x (GL.foldr (\t acc -> addNat (roseSumListFoldr t) acc) Z ts)

-- Constrained combinator whose body genuinely only passes proper subterms.
class HasTag a where
  tagOf :: a -> Bool

instance HasTag Rose where
  tagOf _ = True

{-# TOTAL constrainedWrap #-}
constrainedWrap :: HasTag a => (a -> b) -> List a -> List b
constrainedWrap f xs = P.map f xs

{-# TOTAL roseSumConstrained #-}
roseSumConstrained :: Rose -> Nat
roseSumConstrained (RNode x ts) = addNat x (sumList (constrainedWrap roseSumConstrained ts))
