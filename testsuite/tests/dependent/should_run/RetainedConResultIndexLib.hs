{-# LANGUAGE DataKinds, DependentTypes, GADTs, KindSignatures, PolyKinds,
             ScopedTypeVariables, StandaloneKindSignatures, TypeFamilies,
             TypeOperators, UnsaturatedTypeFamilies #-}
{-# OPTIONS_GHC -O1 #-}
module RetainedConResultIndexLib where

import Data.Kind (Type)
import GHC.Types (Matchability(Unmatchable))

type U = Unmatchable

data Nat = Zero | Succ Nat

data Color = R | B

data KeyExt k = NegInf | PosInf | Key k

leNatBool :: Nat -> Nat -> Bool
leNatBool Zero     _        = True
leNatBool (Succ _) Zero     = False
leNatBool (Succ m) (Succ n) = leNatBool m n

cmpExt :: (k -> k -> Ordering) -> KeyExt k -> KeyExt k -> Ordering
cmpExt _   NegInf  NegInf  = EQ
cmpExt _   NegInf  _       = LT
cmpExt _   _       NegInf  = GT
cmpExt _   PosInf  PosInf  = EQ
cmpExt _   PosInf  _       = GT
cmpExt _   _       PosInf  = LT
cmpExt cmp (Key a) (Key b) = cmp a b

isNotGT :: Ordering -> Bool
isNotGT GT = False
isNotGT _  = True

-- 1. LeftistHeap: explicit forall, unused retained x, retained result Succ rr,
--    post-field existential rl, post-field equalities, strict children.
data LeftistHeap (cmp :: k %U -> k %U -> Ordering) (lo :: KeyExt k) (r :: Nat) :: Type where
  HEmpty :: LeftistHeap cmp lo Zero
  HNode ::
    forall {k} {cmp :: k %U -> k %U -> Ordering} {lo :: KeyExt k}.
    foreach (x :: k) ->
    foreach (rr :: Nat) ->
    forall (rl :: Nat).
    (isNotGT (cmpExt cmp lo (Key x)) ~ True, leNatBool rr rl ~ True) =>
    !(LeftistHeap cmp (Key x) rl) ->
    !(LeftistHeap cmp (Key x) rr) ->
    LeftistHeap cmp lo (Succ rr)

-- 2. Red-Black tree: unused retained k0, ground 'R / 'B, post-field existentials.
data RB (cmp :: k %U -> k %U -> Ordering) (lo :: KeyExt k) (hi :: KeyExt k) (c :: Color) (bh :: Nat) (v :: Type) :: Type where
  RBLeaf :: RB cmp lo hi B Zero v
  RNode ::
    foreach (k0 :: k) ->
    (cmpExt cmp lo (Key k0) ~ LT, cmpExt cmp (Key k0) hi ~ LT) =>
    v ->
    !(RB cmp lo (Key k0) B bh v) ->
    !(RB cmp (Key k0) hi B bh v) ->
    RB cmp lo hi R bh v
  BNode ::
    foreach (k0 :: k) ->
    forall (cl :: Color) (cr :: Color) (bh' :: Nat).
    (cmpExt cmp lo (Key k0) ~ LT, cmpExt cmp (Key k0) hi ~ LT) =>
    v ->
    !(RB cmp lo (Key k0) cl bh' v) ->
    !(RB cmp (Key k0) hi cr bh' v) ->
    RB cmp lo hi B (Succ bh') v

-- 3. Leading existential + leading class context + unused non-closed retained
--    function field + retained result index + ground constructor index.
data Combined (a :: Type) (c :: Color) (n :: Nat) :: Type where
  MkCombined ::
    forall a b.
    Show b =>
    foreach (f :: Bool -> Bool) ->
    foreach (n :: Nat) ->
    b ->
    Combined a R (Succ n)

-- 4. Repeated retained result index with an unused retained field.
data Vec (a :: Type) (n :: Nat) :: Type where
  VNil  :: Vec a Zero
  VCons :: a -> Vec a n -> Vec a (Succ n)

data RepeatedMatrix (a :: Type) (rows :: Nat) (cols :: Nat) :: Type where
  MkRepeatedMatrix ::
    foreach (rows :: Nat) (cols :: Nat) ->
    Vec (Vec a cols) rows ->
    RepeatedMatrix a rows rows
