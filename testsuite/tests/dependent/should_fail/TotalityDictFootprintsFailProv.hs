{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}

-- Provider with partial methods, escaping dictionaries, and a rule head.
module TotalityDictFootprintsFailProv where

data Nat = Z | S Nat

data Dict c where
  Dict :: c => Dict c

class PairOp a where
  goodOp :: a -> Nat
  badOp  :: a -> Nat

instance PairOp Nat where
  goodOp n = n
  badOp  _ = error "partial"

instance PairOp a => PairOp [a] where
  goodOp []     = Z
  goodOp (x:xs) = case goodOp x of { Z -> goodOp xs; S n -> S n }
  badOp  _      = error "partial list"

class PairOp a => SubPair a where
  subBad :: a -> Nat

instance SubPair Nat where
  subBad _ = error "partial sub"

useBad :: PairOp a => a -> Nat
useBad x = badOp x

hideDict :: PairOp a => Dict (PairOp a)
hideDict = Dict

applyDict :: PairOp a => (PairOp a => a -> Nat) -> a -> Nat
applyDict f x = f x

branchBad :: PairOp a => Bool -> a -> Nat
branchBad True  x = goodOp x
branchBad False x = badOp x

useSuperBad :: SubPair a => a -> Nat
useSuperBad x = badOp x

{-# NOINLINE ruledGood #-}
ruledGood :: PairOp a => a -> Nat
ruledGood x = goodOp x

{-# RULES "ruledGood/bad" forall (x :: Nat). ruledGood x = badOp x #-}
