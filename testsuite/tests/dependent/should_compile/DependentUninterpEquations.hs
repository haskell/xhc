{-# LANGUAGE DependentTypes, NoListTuplePuns, AllowAmbiguousTypes #-}

-- Check that:
-- 1. (L3) A saturated call of an uncertified top-level function is accepted as
--    a retained foreach argument and matches its opaque U:f type index.
-- 2. (L2) A structural function calling an uncertified helper publishes
--    checked equations on its U:f family while preserving ClosedEval on closed
--    calls.
module DependentUninterpEquations where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vreplicate :: foreach (n :: Nat) -> a -> Vec n a
vreplicate Z     _ = VNil
vreplicate (S m) x = x :> vreplicate m x

-- Uncertified recursion on Int (no T:fromInt).
fromInt :: Int -> Nat
fromInt 0 = Z
fromInt k = S (fromInt (k - 1))

-- Structural on Maybe Int, calling uncertified fromInt in the Just branch.
orZero :: Maybe Int -> Nat
orZero Nothing  = Z
orZero (Just k) = fromInt k

-- L2: equations on U:orZero reduce both the Nothing branch and the Just branch
-- with a rigid Int variable.
eqNothing :: orZero Nothing :~: Z
eqNothing = Refl

eqJustRigid :: forall (k :: Int). orZero (Just k) :~: fromInt k
eqJustRigid = Refl

-- L2: closed calls still run ClosedEval first.
eqJustClosed :: orZero (Just (2 :: Int)) :~: S (S Z)
eqJustClosed = Refl

-- L2 inside a datatype index.
data Box (m :: Maybe Int) where
  MkBox :: Vec (orZero m) Char -> Box m

emptyBox :: Box Nothing
emptyBox = MkBox VNil

-- L3: uncertified call as a retained argument matches its type signature.
mkDirect :: foreach (k :: Int) -> Vec (fromInt k) Char
mkDirect k = vreplicate (fromInt k) 'x'

-- L2 + L3: calling orZero (Just k) as a retained argument reduces U:orZero
-- to U:fromInt k.
mkViaOrZero :: foreach (k :: Int) -> Vec (fromInt k) Char
mkViaOrZero k = vreplicate (orZero (Just k)) 'x'

-- L3 with a literal Int argument when the result index stays existential.
vlen :: Vec n a -> Int
vlen VNil      = 0
vlen (_ :> xs) = 1 + vlen xs

mkLit :: Int
mkLit = vlen (vreplicate (fromInt 2) 'x')
