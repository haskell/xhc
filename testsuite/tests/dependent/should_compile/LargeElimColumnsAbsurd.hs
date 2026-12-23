{-# LANGUAGE DataKinds, DependentTypes, EmptyCase, EmptyDataDecls, GADTs #-}
module LargeElimColumnsAbsurd where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data V
data K = Good | Bad V

pick :: K -> Bool -> Type
pick Good True = Int
pick Good False = Bool
pick (Bad v) _ = case v of {}

one :: pick Good True :~: Int
one = Refl

two :: pick Good False :~: Bool
two = Refl
