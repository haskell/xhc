{-# LANGUAGE DependentTypes, MagicHash, TypeFamilies #-}
module Main where

import Data.Type.Equality ((:~:)(Refl))
import GHC.Exts (Int#)
import NativeDataFamilyPrimitiveProvider

type family IsSeven (x :: Entry Bool) :: Bool where
  IsSeven ('Signed 7#) = True
  IsSeven ('Unsigned 7##) = True
  IsSeven x = False

signed :: IsSeven ('Signed 7#) :~: True
signed = Refl

unsigned :: IsSeven ('Unsigned 7##) :~: True
unsigned = Refl

other :: IsSeven ('Unsigned 8##) :~: False
other = Refl

type family PackedSeven (x :: Packed Int#) :: Bool where
  PackedSeven ('Pack 7#) = True
  PackedSeven x = False

type family PackedTrue (x :: Packed Bool) :: Bool where
  PackedTrue ('Pack b) = b

type family Boxed (x :: Box Bool) :: Bool where
  Boxed ('BoxBool b) = b

packed :: (PackedSeven ('Pack 7#) :~: True, PackedTrue ('Pack False) :~: False)
packed = (Refl, Refl)

boxed :: Boxed ('BoxBool True) :~: True
boxed = Refl

main :: IO ()
main = case (signed, unsigned, other, packed, boxed) of
  (Refl, Refl, Refl, (Refl, Refl), Refl) -> print (value (Signed 7#), value (Unsigned 8##))
