{-# LANGUAGE DataKinds, DependentTypes, EmptyCase, GADTs, PolyKinds, RankNTypes, ScopedTypeVariables #-}
-- Well-founded recursion over accessibility predicates (Acc), including
-- let-bound, curried, and multi-step accessibility peeling, plus strong
-- recursion for natural-number division.
module TotalityWellFoundedAcc where

import Data.Kind (Type)

data Void

absurd :: Void -> a
absurd v = case v of {}

data Nat = Zero | Succ Nat

data LE (m :: Nat) (n :: Nat) where
  LEZero :: LE Zero n
  LESucc :: LE m n -> LE (Succ m) (Succ n)

data LTNat (m :: Nat) (n :: Nat) where
  MkLT :: LE (Succ m) n -> LTNat m n

leRefl :: foreach (n :: Nat) -> LE n n
leRefl Zero     = LEZero
leRefl (Succ n) = LESucc (leRefl n)

leTrans :: LE a b -> LE b c -> LE a c
leTrans LEZero     _          = LEZero
leTrans (LESucc p) (LESucc q) = LESucc (leTrans p q)

leSuccR :: LE m n -> LE m (Succ n)
leSuccR LEZero     = LEZero
leSuccR (LESucc p) = LESucc (leSuccR p)

ltSuccToLe :: LTNat m (Succ n) -> LE m n
ltSuccToLe (MkLT (LESucc p)) = p

notLtZero :: LTNat m Zero -> Void
notLtZero (MkLT p) = case p of {}

data Acc (r :: a -> a -> Type) (x :: a) where
  Acc :: (forall y. r y x -> Acc r y) -> Acc r x

data AccF (r :: a -> a -> Type) (x :: a) where
  AccF :: (foreach (y :: a) -> r y x -> AccF r y) -> AccF r x

-- Direct accessibility induction.
accInd :: forall a (r :: a -> a -> Type) (p :: a -> Type).
          (forall x. (forall y. r y x -> p y) -> p x)
       -> forall x. Acc r x -> p x
accInd step (Acc f) = step (\lt -> accInd step (f lt))

-- Strong induction with foreach and direct application of the AccF field.
strongInd :: forall (p :: Nat -> Type).
             (foreach (x :: Nat) -> (foreach (y :: Nat) -> LTNat y x -> p y) -> p x)
          -> foreach (x :: Nat) -> AccF LTNat x -> p x
strongInd step x (AccF f) = step x (\y lt -> strongInd step y (f y lt))

-- Strong induction with a let-bound accessibility subterm under foreach.
strongIndLet :: forall (p :: Nat -> Type).
                (foreach (x :: Nat) -> (foreach (y :: Nat) -> LTNat y x -> p y) -> p x)
             -> foreach (x :: Nat) -> AccF LTNat x -> p x
strongIndLet step x (AccF f) = step x (\y lt -> let sub = f y lt in strongIndLet step y sub)

-- Strong induction with a curried partial application of the AccF field.
strongIndCurried :: forall (p :: Nat -> Type).
                    (foreach (x :: Nat) -> (foreach (y :: Nat) -> LTNat y x -> p y) -> p x)
                 -> foreach (x :: Nat) -> AccF LTNat x -> p x
strongIndCurried step x (AccF f) = step x (\y lt -> let h = f y in strongIndCurried step y (h lt))

-- Multi-step accessibility peeling through a nested case match.
wfRecTwoStep :: forall a (r :: a -> a -> Type) (p :: a -> Type).
                (forall x. (forall y. r y x -> p y) -> p x)
             -> forall x. Acc r x -> p x
wfRecTwoStep step (Acc f) = step (\lt -> case f lt of
  Acc g -> step (\lt2 -> wfRecTwoStep step (g lt2)))

-- Every natural number is accessible under LTNat.
wfNatGo :: foreach (n :: Nat) -> forall m. LE m n -> AccF LTNat m
wfNatGo Zero     LEZero = AccF (\_ lt -> absurd (notLtZero lt))
wfNatGo (Succ n) le     = AccF (\_ (MkLT lt) -> wfNatGo n (ltSuccToLe (MkLT (leTrans lt le))))

wfNat :: foreach (n :: Nat) -> AccF LTNat n
wfNat n = wfNatGo n (leRefl n)

-- Well-founded subtraction helper returning either remainder < divisor
-- or difference strictly smaller than dividend (for non-zero divisor).
data SubResult (n :: Nat) where
  SubDone :: Nat -> SubResult n
  SubStep :: foreach (k :: Nat) -> LTNat k n -> SubResult n

subStep :: foreach (n :: Nat) -> foreach (d :: Nat) -> SubResult n
subStep Zero     _        = SubDone Zero
subStep (Succ n) Zero     = SubStep n (MkLT (leRefl (Succ n)))
subStep (Succ n) (Succ d) = case subStep n d of
  SubDone r           -> SubDone (Succ r)
  SubStep k (MkLT lt) -> SubStep k (MkLT (leSuccR lt))

data DivMod = DivMod Nat Nat

-- Well-founded natural-number division by (Succ d) verified total via AccF.
divModAcc :: foreach (n :: Nat) -> foreach (d :: Nat) -> AccF LTNat n -> DivMod
divModAcc n d (AccF f) = case subStep n d of
  SubDone r    -> DivMod Zero r
  SubStep k lt ->
    let sub = f k lt
    in case divModAcc k d sub of
         DivMod q r -> DivMod (Succ q) r

divModNat :: foreach (n :: Nat) -> foreach (d :: Nat) -> DivMod
divModNat n d = divModAcc n d (wfNat n)
