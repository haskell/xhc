{-# LANGUAGE DataKinds, DependentTypes, GADTs, Strict #-}
module LargeElimColumnsStrict where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

pick :: Bool -> Bool -> Type
pick True True = Int
pick True False = Bool
pick False True = Char
pick False False = Ordering

one :: pick True True :~: Int
one = Refl

two :: pick False False :~: Ordering
two = Refl
