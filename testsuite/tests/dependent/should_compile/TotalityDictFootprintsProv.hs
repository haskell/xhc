{-# LANGUAGE DependentTypes #-}

-- Provider exporting per-method dictionary footprints and DFun summaries.
module TotalityDictFootprintsProv where

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     y = y
plus (S x) y = S (plus x y)

class PairOp a where
  goodOp :: a -> Nat
  badOp  :: a -> Nat

instance PairOp Nat where
  goodOp n = n
  badOp  _ = error "partial"

instance PairOp a => PairOp [a] where
  goodOp []       = Z
  goodOp (x : xs) = plus (goodOp x) (goodOp xs)
  badOp  _        = error "partial list"

class PairOp a => SubPair a where
  subBad :: a -> Nat

instance SubPair Nat where
  subBad _ = error "partial sub"

instance SubPair a => SubPair [a] where
  subBad _ = error "partial sub list"

useGood :: PairOp a => a -> Nat
useGood x = goodOp x

useGoodWrap :: PairOp a => a -> Nat
useGoodWrap = useGood

useSuperGood :: SubPair a => a -> Nat
useSuperGood x = useGood x

sumGoodList :: PairOp a => [a] -> Nat
sumGoodList []       = Z
sumGoodList (x : xs) = plus (goodOp x) (sumGoodList xs)
