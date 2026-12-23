{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns -Werror=non-total #-}

module SizeSummaryClient where

import SizeSummaryProvider

type List a = [a]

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

{-# TOTAL divNat #-}
divNat :: Nat -> Nat -> Nat
divNat Z     _ = Z
divNat (S m) n = S (divNat (minus m n) n)

{-# TOTAL div2Rec #-}
div2Rec :: Nat -> Nat
div2Rec Z     = Z
div2Rec (S n) = S (div2Rec (div2 n))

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

{-# TOTAL quicksort #-}
quicksort :: List Nat -> List Nat
quicksort []       = []
quicksort (p : xs) =
  appendL (quicksort (myFilter (\y -> ltNat y p) xs))
          (p : quicksort (myFilter (\y -> leNat p y) xs))

{-# TOTAL takeDropTailRec #-}
takeDropTailRec :: Nat -> List Nat -> Nat
takeDropTailRec _ []       = Z
takeDropTailRec k (x : xs) =
  addNat x (addNat (takeDropTailRec k (myTake k xs))
                   (addNat (takeDropTailRec k (myDrop k xs))
                           (takeDropTailRec k (safeTail xs))))

data PTree = PLeaf Nat | PNode (PTree, PTree)

{-# TOTAL pairRec #-}
pairRec :: PTree -> Nat
pairRec (PLeaf n) = n
pairRec (PNode p) = addNat (pairRec (myFst p)) (pairRec (mySnd p))
