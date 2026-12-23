{-# LANGUAGE DependentTypes, TypeFamilies, DataKinds, GADTs, PolyKinds #-}
-- Multi-equation functions with interior qualified constraints after foreach
-- binders should split variable-prefix clauses into an inner lambda checked
-- under the interior constraint.
module RetainedInteriorConstraintMatch where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.Types (Matchability(Unmatchable))

type U = Unmatchable

data Nat = Zero | Succ Nat

data Ext k = NegInf | Key k

isNotGT :: Ordering -> Bool
isNotGT GT = False
isNotGT LT = True
isNotGT EQ = True

cmpExt :: (k -> k -> Ordering) -> Ext k -> Ext k -> Ordering
cmpExt _ NegInf NegInf = EQ
cmpExt _ NegInf (Key _) = LT
cmpExt _ (Key _) NegInf = GT
cmpExt cmp (Key x) (Key y) = cmp x y

data IsOrder (cmp :: k %U -> k %U -> Ordering) where
  MkIsOrder ::
    forall {k} {cmp :: k %U -> k %U -> Ordering}.
    ( foreach (a :: Ext k) ->
      foreach (b :: Ext k) ->
      foreach (c :: Ext k) ->
      (isNotGT (cmpExt cmp a b) :~: True) ->
      (isNotGT (cmpExt cmp b c) :~: True) ->
      isNotGT (cmpExt cmp a c) :~: True
    ) ->
    IsOrder cmp

data Heap (cmp :: k %U -> k %U -> Ordering) (lo :: Ext k) (r :: Nat) where
  HEmpty :: Heap cmp lo Zero
  HNode ::
    forall {k} {cmp :: k %U -> k %U -> Ordering} {lo :: Ext k} {r :: Nat} {r1 :: Nat} {r2 :: Nat}.
    foreach (x :: k) ->
    (r ~ Succ r2, isNotGT (cmpExt cmp lo (Key x)) ~ True) =>
    Nat ->
    Heap cmp (Key x) r1 ->
    Heap cmp (Key x) r2 ->
    Heap cmp lo r

-- Multi-equation pattern match after an interior constraint with wildcards in
-- the first clause and variables in the second.
weakenHeap ::
  forall {k} {r :: Nat}.
  foreach (cmp :: k -> k -> Ordering) ->
  IsOrder cmp ->
  foreach (lo1 :: Ext k) ->
  foreach (lo2 :: Ext k) ->
  (isNotGT (cmpExt cmp lo1 lo2) ~ True) =>
  Heap cmp lo2 r ->
  Heap cmp lo1 r
weakenHeap _ _ _ _ HEmpty = HEmpty
weakenHeap cmp ord lo1 lo2 (HNode x rk l r) =
  case ord of
    MkIsOrder tr -> case tr lo1 lo2 (Key x) Refl Refl of
      Refl -> HNode x rk l r

-- Chained interior constraints across multiple foreach binders.
chainedConstraints ::
  forall {k} {r :: Nat}.
  foreach (cmp :: k -> k -> Ordering) ->
  (cmp ~ cmp) =>
  IsOrder cmp ->
  foreach (lo1 :: Ext k) ->
  foreach (lo2 :: Ext k) ->
  (isNotGT (cmpExt cmp lo1 lo2) ~ True) =>
  Heap cmp lo2 r ->
  Heap cmp lo1 r
chainedConstraints _ _ _ _ HEmpty = HEmpty
chainedConstraints cmp ord lo1 lo2 (HNode x rk l r) =
  case ord of
    MkIsOrder tr -> case tr lo1 lo2 (Key x) Refl Refl of
      Refl -> HNode x rk l r

-- Ordinary constructor pattern in the prefix before an interior constraint
-- alongside a variable-pattern foreach binder.
prefixOrdinaryCon ::
  forall {k} {r :: Nat}.
  foreach (cmp :: k -> k -> Ordering) ->
  Maybe (IsOrder cmp) ->
  foreach (lo1 :: Ext k) ->
  foreach (lo2 :: Ext k) ->
  (isNotGT (cmpExt cmp lo1 lo2) ~ True) =>
  Heap cmp lo2 r ->
  Maybe (Heap cmp lo1 r)
prefixOrdinaryCon _ Nothing _ _ _ = Nothing
prefixOrdinaryCon _ (Just _) _ _ HEmpty = Just HEmpty
prefixOrdinaryCon cmp (Just ord) lo1 lo2 (HNode x rk l r) =
  case ord of
    MkIsOrder tr -> case tr lo1 lo2 (Key x) Refl Refl of
      Refl -> Just (HNode x rk l r)

data Tag (b :: Bool) where
  TagT :: Tag True
  TagF :: Tag False

-- Single-equation match whose later foreach binder appears after a constraint.
singleRetainedAfterConstraint ::
  foreach (a :: Bool) ->
  (a ~ a) =>
  foreach (b :: Bool) ->
  Tag b ->
  Tag b
singleRetainedAfterConstraint _ True TagT = TagT
singleRetainedAfterConstraint _ False TagF = TagF
