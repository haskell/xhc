{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Regression test for kindHoldsTypesState memoisation on mutually recursive
-- parameterised algebraic datatypes and closed type family ordering in
-- isOpaqueFamilyWith.
module TotalityKindHoldsTypesParam where

import Data.Kind (Type)

data Idx = IZ | IS Idx

data A (i :: Idx)
  = A1 (B i) (C i) (D i) (E i) (F i)
  | A2 (B i) (C i) (D i) (E i) (F i)
  | A3 (B i) (C i) (D i) (E i) (F i)
  | A4 (B i) (C i) (D i) (E i) (F i)
  | A5 (B i) (C i) (D i) (E i) (F i)
  | A6 (B i) (C i) (D i) (E i) (F i)

data B (i :: Idx)
  = B1 (A i) (C i) (D i) (E i) (F i)
  | B2 (A i) (C i) (D i) (E i) (F i)
  | B3 (A i) (C i) (D i) (E i) (F i)
  | B4 (A i) (C i) (D i) (E i) (F i)
  | B5 (A i) (C i) (D i) (E i) (F i)

data C (i :: Idx)
  = C1 (A i) (B i) (D i) (E i) (F i)
  | C2 (A i) (B i) (D i) (E i) (F i)
  | C3 (A i) (B i) (D i) (E i) (F i)
  | C4 (A i) (B i) (D i) (E i) (F i)

data D (i :: Idx)
  = D1 (A i) (B i) (C i) (E i) (F i)
  | D2 (A i) (B i) (C i) (E i) (F i)
  | D3 (A i) (B i) (C i) (E i) (F i)
  | D4 (A i) (B i) (C i) (E i) (F i)

data E (i :: Idx)
  = E1 (A i) (B i) (C i) (D i) (F i)
  | E2 (A i) (B i) (C i) (D i) (F i)
  | E3 (A i) (B i) (C i) (D i) (F i)
  | E4 (A i) (B i) (C i) (D i) (F i)

data F (i :: Idx)
  = F1 (A i) (B i) (C i) (D i) (E i)
  | F2 (A i) (B i) (C i) (D i) (E i)
  | F3 (A i) (B i) (C i) (D i) (E i)
  | F4 (A i) (B i) (C i) (D i) (E i)

type family StepA1 (i :: Idx) (a :: A i) :: A i where
  StepA1 i a = StepA2 i a

type family StepA2 (i :: Idx) (a :: A i) :: A i where
  StepA2 i a = StepA3 i a

type family StepA3 (i :: Idx) (a :: A i) :: A i where
  StepA3 i a = a

data WrapA (i :: Idx) (a :: A i) where
  MkWrapA :: WrapA i a -> WrapA i (StepA1 i a)
