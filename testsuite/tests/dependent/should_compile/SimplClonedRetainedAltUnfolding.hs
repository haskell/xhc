{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
-- Regression test: cloned retained binders at depth 0 and seq-rule firings
-- must preserve retained-index status in altKeepsRetainedIndex and must not
-- attach constructor/OtherCon unfoldings to live retained indices.
module SimplClonedRetainedAltUnfolding (shadowMatch, seqMatch) where

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

vlen :: Vec n a -> Int
vlen VNil         = 0
vlen (VCons _ xs) = 1 + vlen xs

-- Shadowed binder forcing binder cloning during simplification.
shadowMatch :: foreach (n :: Nat) -> foreach (m :: Nat) -> Vec n Char -> Vec m Char -> Int
shadowMatch n m vn vm =
  let inner :: foreach (n :: Nat) -> Vec n Char -> Int
      inner Z     VNil         = 0
      inner (S k) (VCons _ xs) = 1 + inner k xs
  in inner n vn + inner m vm

-- Explicit seq on a retained index followed by dependent case matching.
seqMatch :: foreach (n :: Nat) -> Vec n Char -> Int
seqMatch n xs = n `seq` case n of
  Z   -> vlen xs
  S _ -> vlen xs
