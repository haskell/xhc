{-# LANGUAGE DependentTypes #-}

-- Rebuilding a GADT node without decreasing, with a larger subterm, or with
-- unsafe evidence must remain rejected as non-total.
module TotalityGadtRebuildFail where

data Nat = Z | S Nat

data Heap (r :: Nat) where
  HEmpty :: Heap 'Z
  HNode  :: forall {r :: Nat} (rr :: Nat). (r ~ 'S rr) => Int -> Heap rr -> Heap r

data SomeHeap where
  MkSomeHeap :: Heap r -> SomeHeap

{-# TOTAL badRebuildSame #-}
badRebuildSame :: Heap r1 -> Heap r2 -> SomeHeap
badRebuildSame HEmpty h = MkSomeHeap h
badRebuildSame h HEmpty = MkSomeHeap h
badRebuildSame (HNode x r1) (HNode y r2) =
  badRebuildSame (HNode x r1) (HNode y r2)

{-# TOTAL badRebuildGrow #-}
badRebuildGrow :: Heap r1 -> Heap r2 -> SomeHeap
badRebuildGrow HEmpty h = MkSomeHeap h
badRebuildGrow h HEmpty = MkSomeHeap h
badRebuildGrow (HNode x r1) (HNode y r2)
  | x <= y    = badRebuildGrow r1 (HNode y (HNode x r2))
  | otherwise = badRebuildGrow (HNode x (HNode y r1)) r2

data Vec (n :: Nat) a where
  VNil  :: Vec 'Z a
  VCons :: a -> Vec n a -> Vec ('S n) a

{-# TOTAL badRebuildVecSame #-}
badRebuildVecSame :: Vec n Int -> Vec m Int -> Int
badRebuildVecSame VNil _ = 0
badRebuildVecSame _ VNil = 0
badRebuildVecSame (VCons x xs) (VCons y ys) =
  badRebuildVecSame (VCons x xs) (VCons y ys)

{-# TOTAL badRebuildErrField #-}
badRebuildErrField :: Heap r1 -> Heap r2 -> SomeHeap
badRebuildErrField HEmpty h = MkSomeHeap h
badRebuildErrField h HEmpty = MkSomeHeap h
badRebuildErrField (HNode x r1) (HNode y r2) =
  badRebuildErrField r1 (HNode (error "boom") r2)
