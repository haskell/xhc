{-# LANGUAGE DependentTypes, DeriveGeneric, OverloadedLists, TypeFamilies #-}

-- The methods of Generic and IsList use an associated type. An instance is
-- total when the type of its dictionary is completely known and positive.
module TotalityOpenFamilyClass where

import Data.Kind (Type)
import GHC.Generics
import GHC.IsList (IsList (..))

data Nat = Z | S Nat deriving Generic

data Shape = Pair Nat Nat | None deriving Generic

{-# TOTAL swap #-}
swap :: Shape -> Shape
swap p = case from p of
  M1 (L1 (M1 (M1 (K1 a) :*: M1 (K1 b)))) -> to (M1 (L1 (M1 (M1 (K1 b) :*: M1 (K1 a)))))
  M1 (R1 (M1 U1))                        -> None

-- A function that is polymorphic in the class is total.
{-# TOTAL roundTrip #-}
roundTrip :: Generic a => a -> a
roundTrip x = to (from x)

{-# TOTAL closed #-}
closed :: Shape
closed = roundTrip (swap (Pair Z (S Z)))

-- Recursive datatypes with a parameter, and an instance of Generic1.
data List a = Nil | Cons a (List a) deriving (Generic, Generic1)

data Rose a = Rose a (List (Rose a)) deriving Generic

{-# TOTAL closedRose #-}
closedRose :: Rose Nat
closedRose = roundTrip (Rose Z (Cons (Rose (S Z) Nil) Nil))

-- A local instance of IsList, and the instance of the list type.
instance IsList (List a) where
  type Item (List a) = a
  fromList []       = Nil
  fromList (x : xs) = Cons x (fromList xs)
  toList Nil         = []
  toList (Cons x xs) = x : toList xs

{-# TOTAL viaList #-}
viaList :: IsList l => l -> l
viaList xs = fromList (toList xs)

{-# TOTAL two #-}
two :: List Nat
two = viaList (Cons Z (Cons (S Z) Nil))

{-# TOTAL twoPlain #-}
twoPlain :: [Nat]
twoPlain = viaList [Z, S Z]

-- A class with a standalone open family and an associated data family.
type family Arg a :: Type
type instance Arg Nat = Shape

class Consume a where
  data Out a
  consume :: Arg a -> Out a -> a

instance Consume Nat where
  data Out Nat = NoOut | Out Nat
  consume _ NoOut   = Z
  consume _ (Out n) = n

{-# TOTAL runConsume #-}
runConsume :: Consume a => Arg a -> Out a -> a
runConsume = consume

{-# TOTAL consumed #-}
consumed :: Nat
consumed = runConsume None (Out (S Z))
