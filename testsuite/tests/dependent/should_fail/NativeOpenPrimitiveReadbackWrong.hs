{-# LANGUAGE DependentTypes, MagicHash, TypeFamilies #-}
module NativeOpenPrimitiveReadbackWrong where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl))
import GHC.Exts (Double#, Int#, Word#)
import NativeOpenPrimitiveReadbackProvider
  (signed (..), unsigned (..), negativeZero (..), boxedNegativeZero (..), boxedNegativeZeroPair (..))

type family IsWrongSigned (i :: Int#) :: Bool where
  IsWrongSigned 7# = True
  IsWrongSigned _ = False

type family IsWrongUnsigned (w :: Word#) :: Bool where
  IsWrongUnsigned 9## = True
  IsWrongUnsigned _ = False

type family IsPositiveZero (d :: Double#) :: Bool where
  IsPositiveZero 0.0## = True
  IsPositiveZero _ = False

signedProof :: forall (b :: Bool). Proxy b -> IsWrongSigned (signed b) :~: True
signedProof _ = Refl

unsignedProof :: forall (b :: Bool). Proxy b -> IsWrongUnsigned (unsigned b) :~: True
unsignedProof _ = Refl

doubleProof :: forall (b :: Bool). Proxy b -> IsPositiveZero (negativeZero b) :~: True
doubleProof _ = Refl

boxedDoubleProof :: forall (b :: Bool). Proxy b -> boxedNegativeZero b :~: (0.0 :: Double)
boxedDoubleProof _ = Refl

boxedDoublePairProof :: forall (b :: Bool). Proxy b -> boxedNegativeZeroPair b :~: '((0.0 :: Double), b)
boxedDoublePairProof _ = Refl
