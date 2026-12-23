{-# LANGUAGE DependentTypes, TypeFamilies #-}
module Main where

import Data.Type.Equality ((:~:)(Refl))
import NativeRetainedFamilyResultProvider

type family Reveal (p :: Pick b) :: Bool where
  Reveal ('Choose b) = b

type family IsFixed (p :: Table (Maybe Int)) :: Bool where
  IsFixed ('Fixed b) = b
  IsFixed p = False

type family IsValue (p :: Table (Maybe Bool)) :: Bool where
  IsValue ('Value _ @Bool b) = b

choice :: Reveal ('Choose True) :~: True
choice = Refl

fixed :: IsFixed ('Fixed True) :~: True
fixed = Refl

late :: IsValue ('Value False @Bool True) :~: True
late = Refl

pick :: Pick b -> Maybe (b :~: True)
pick (Choose True) = Just Refl
pick (Choose False) = Nothing

run :: Table (Maybe a) -> a
run (Fixed _) = 7
run (Value _ x) = x

main :: IO ()
main = case (choice, fixed, late, pick (Choose True), pick (Choose False)) of
  (Refl, Refl, Refl, Just Refl, Nothing) -> print (run (Fixed True), run (Value False True))
