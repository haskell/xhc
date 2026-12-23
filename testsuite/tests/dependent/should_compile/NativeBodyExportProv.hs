{-# LANGUAGE DependentTypes #-}
-- The export list exports the body of pr, and only the type of half and notB.
module NativeBodyExportProv
  ( Nat (..), Vec (..)
  , pr (..), half, notB
  , st, halfVec, prVec, onlyOne
  ) where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Vec :: Type -> Nat -> Type where
  Nil  :: Vec a Zero
  (:>) :: a -> Vec a n -> Vec a (Succ n)
infixr 5 :>

pr :: Nat -> Nat
pr Zero = Zero
pr (Succ n) = n

half :: Nat -> Nat
half Zero = Zero
half (Succ Zero) = Zero
half (Succ (Succ n)) = Succ (half n)

notB :: Bool -> Bool
notB True = False
notB False = True

-- The defining module reduces half.
halfVec :: Vec Bool (half (Succ (Succ Zero)))
halfVec = True :> Nil

st :: Vec a n -> Vec a (pr n)
st Nil = Nil
st (_ :> t) = t

prVec :: Vec Bool (pr (Succ (Succ Zero)))
prVec = True :> Nil

onlyOne :: Vec a (Succ Zero) -> Int
onlyOne (_ :> Nil) = 1
