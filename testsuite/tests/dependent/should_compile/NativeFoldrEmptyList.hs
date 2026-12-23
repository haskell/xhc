{-# LANGUAGE DependentTypes, NoListTuplePuns, AllowAmbiguousTypes #-}
-- Prelude foldr reduces in a type when the list operand is a bare [].
-- A bare [] has the kind forall a. List a, so GHC removes the outer invisible
-- quantifiers before it looks for the list instance of the method.
module NativeFoldrEmptyList where

import Data.List (List)
import Data.Type.Equality ((:~:) (Refl))

foldrNil :: forall (f :: Bool -> Bool -> Bool) (z :: Bool). foldr f z [] :~: z
foldrNil = Refl

foldrCons :: forall (f :: Bool -> Bool -> Bool) (z :: Bool) (x :: Bool) (xs :: List Bool).
             foldr f z (x : xs) :~: f x (foldr f z xs)
foldrCons = Refl
