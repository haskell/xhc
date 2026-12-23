{-# LANGUAGE DependentTypes, MagicHash, NoListTuplePuns, TypeFamilies, UnboxedSums #-}
module Client where

import Data.Type.Equality ((:~:)(Refl))
import Provider

type family IsLeft (value :: Binary) :: Bool where
  IsLeft (# value | #) = value
  IsLeft (# | value #) = False

type family IsSeven (value :: Ternary) :: Bool where
  IsSeven (# | 7# | #) = True

type family IsLeftData (value :: SumData) :: Bool where
  IsLeftData ('WrapData value) = IsLeft value

type family IsLeftNewtype (value :: SumNewtype) :: Bool where
  IsLeftNewtype ('WrapNewtype value) = IsLeft value

left :: IsLeft LeftTrue :~: True
left = Refl

right :: IsLeft RightTrue :~: False
right = Refl

sourceLeft :: IsLeft SourceLeft :~: True
sourceLeft = Refl

sourceRight :: IsLeft SourceRight :~: False
sourceRight = Refl

middle :: IsSeven (# | 7# | #) :~: True
middle = Refl

leftData :: IsLeftData LeftData :~: True
leftData = Refl

rightData :: IsLeftData RightData :~: False
rightData = Refl

leftNewtype :: IsLeftNewtype LeftNewtype :~: True
leftNewtype = Refl

rightNewtype :: IsLeftNewtype RightNewtype :~: False
rightNewtype = Refl
