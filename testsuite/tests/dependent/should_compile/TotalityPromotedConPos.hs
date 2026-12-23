{-# LANGUAGE DataKinds, DependentTypes #-}
-- Check that promoted data constructors in strictly positive index positions
-- (such as list cons in Sorted and promoted pairs in PairView) pass strict
-- positivity checking.
module TotalityPromotedConPos where

import Data.Kind (Type)

data Nat = Z | S Nat

data NotGT (o :: Ordering) where
  NotGTLT :: NotGT 'LT
  NotGTEQ :: NotGT 'EQ

data Sorted (cmp :: a -> a -> Ordering) (xs :: [a]) where
  SNil   :: Sorted cmp '[]
  SSing  :: Sorted cmp '[x]
  SCons  :: forall {a} {cmp :: a -> a -> Ordering} (x :: a) (y :: a) (ys :: [a]).
            NotGT (cmp x y) -> Sorted cmp (y ': ys) -> Sorted cmp (x ': y ': ys)

data PairTag (p :: (a, b)) where
  MkPairTag :: PairTag '(x, y)

data PairView (p :: (a, b)) where
  MkPairView :: forall {a} {b} (x :: a) (y :: b). PairTag '(x, y) -> PairView '(x, y)

{-# TOTAL sortedLen #-}
sortedLen :: Sorted cmp xs -> Nat
sortedLen SNil         = Z
sortedLen SSing        = S Z
sortedLen (SCons _ xs) = S (sortedLen xs)

{-# TOTAL pairViewUnit #-}
pairViewUnit :: PairView p -> ()
pairViewUnit (MkPairView MkPairTag) = ()
