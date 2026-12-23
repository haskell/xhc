{-# LANGUAGE DependentTypes #-}

-- Rebuilding a matched GADT constructor with fresh equality evidence must
-- preserve size-change relations on the remaining fields.
module TotalityGadtRebuild where

data Nat = Z | S Nat

data Heap (r :: Nat) where
  HEmpty :: Heap 'Z
  HNode  :: forall {r :: Nat} (rr :: Nat). (r ~ 'S rr) => Int -> Heap rr -> Heap r

data SomeHeap where
  MkSomeHeap :: Heap r -> SomeHeap

{-# TOTAL mergeExplicitEq #-}
mergeExplicitEq :: Heap r1 -> Heap r2 -> SomeHeap
mergeExplicitEq HEmpty h = MkSomeHeap h
mergeExplicitEq h HEmpty = MkSomeHeap h
mergeExplicitEq (HNode x r1) (HNode y r2)
  | x <= y    = case mergeExplicitEq r1 (HNode y r2) of MkSomeHeap m -> MkSomeHeap (HNode x m)
  | otherwise = case mergeExplicitEq (HNode x r1) r2 of MkSomeHeap m -> MkSomeHeap (HNode y m)

data Vec (n :: Nat) a where
  VNil  :: Vec 'Z a
  VCons :: a -> Vec n a -> Vec ('S n) a

{-# TOTAL zipRebuildVec #-}
zipRebuildVec :: Vec n Int -> Vec m Int -> Int
zipRebuildVec VNil _ = 0
zipRebuildVec _ VNil = 0
zipRebuildVec (VCons x xs) (VCons y ys)
  | x <= y    = x + zipRebuildVec xs (VCons y ys)
  | otherwise = y + zipRebuildVec (VCons x xs) ys

data RHeap (r :: Nat) where
  RHEmpty :: RHeap 'Z
  RHNode  :: foreach (rr :: Nat) -> (r ~ 'S rr) => Int -> RHeap rr -> RHeap r

data SomeRHeap where
  MkSomeRHeap :: foreach (r :: Nat) -> RHeap r -> SomeRHeap

{-# TOTAL mergeRetained #-}
mergeRetained :: RHeap r1 -> RHeap r2 -> SomeRHeap
mergeRetained RHEmpty RHEmpty          = MkSomeRHeap Z RHEmpty
mergeRetained RHEmpty (RHNode r y h)   = MkSomeRHeap (S r) (RHNode r y h)
mergeRetained (RHNode r x h) RHEmpty   = MkSomeRHeap (S r) (RHNode r x h)
mergeRetained (RHNode r1x x h1) (RHNode r2x y h2)
  | x <= y    = case mergeRetained h1 (RHNode r2x y h2) of MkSomeRHeap r m -> MkSomeRHeap (S r) (RHNode r x m)
  | otherwise = case mergeRetained (RHNode r1x x h1) h2 of MkSomeRHeap r m -> MkSomeRHeap (S r) (RHNode r y m)
