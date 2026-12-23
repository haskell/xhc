{-# LANGUAGE MagicHash, PolyKinds, TypeFamilies, UnliftedDatatypes, UnliftedNewtypes #-}
module NativeDataFamilyPrimitiveProvider (Entry(..), Packed(..), Box(..), value) where

import GHC.Exts (Int(I#), Int#, TYPE, UnliftedType, Word(W#), Word#)

data family Entry a
data instance Entry Bool = Signed Int# | Unsigned Word#

data family Packed (a :: TYPE r) :: TYPE r
newtype instance Packed (a :: TYPE r) = Pack a

data family Box a :: UnliftedType
data instance Box Bool = BoxBool Bool

value :: Entry Bool -> Integer
value (Signed n) = toInteger (I# n)
value (Unsigned n) = toInteger (W# n)
