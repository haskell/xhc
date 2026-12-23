{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- Equations with a stuck application in a strictly positive position, and
-- recursive closed families, do not make a binding unverified.
module TotalityFamilyEquations where

data Nat = Z | S Nat
data List a = Nil | Cons a (List a)

type family Elem a
type instance Elem (Maybe a) = Elem a
type instance Elem (List a) = a
type instance Elem Bool = Nat

{-# TOTAL wrap #-}
wrap :: Elem a -> Elem (Maybe a)
wrap x = x

{-# TOTAL unwrapBool #-}
unwrapBool :: Elem (Maybe (Maybe Bool)) -> Nat
unwrapBool x = x

-- The stuck application is the result of a function and a field of a list.
type family Row a
type instance Row (List a) = Nat -> List (Elem a)

{-# TOTAL rowAt #-}
rowAt :: Row (List a) -> List (Elem a)
rowAt f = f Z

-- A closed family that uses itself to the left of an arrow at a smaller argument.
data Code = Base | Arr Code Code

type family El (c :: Code) where
  El Base      = Nat
  El (Arr a b) = El a -> El b

{-# TOTAL apply #-}
apply :: El (Arr a b) -> El a -> El b
apply f x = f x

{-# TOTAL two #-}
two :: Nat
two = apply @(Arr Base Base) @Base (\f -> f (S Z)) S

-- The equation at Char is non-positive, because `Mixed Int` is stuck to the left
-- of an arrow. A use at Bool does not touch it.
type family Mixed a
type instance Mixed Char = Mixed Int -> Nat
type instance Mixed Bool = Nat -> Nat

{-# TOTAL atBool #-}
atBool :: Mixed Bool -> Nat
atBool f = f Z

{-# TOTAL toBool #-}
toBool :: Mixed Bool
toBool n = S n

-- A cast that uses only a local equality has no step with an equation.
{-# TOTAL viaGiven #-}
viaGiven :: (Mixed a ~ b) => Mixed a -> b
viaGiven x = x
