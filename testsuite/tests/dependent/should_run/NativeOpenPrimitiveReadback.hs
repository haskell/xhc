{-# LANGUAGE DependentTypes, MagicHash, NegativeLiterals, TypeFamilies #-}
module Main where

import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))
import GHC.Exts (Char(C#), Char#, Double(D#), Double#, Float(F#), Float#, Int(I#), Int#, Word(W#), Word#)
import NativeOpenPrimitiveReadbackProvider
  ( signed (..), unsigned (..), character (..), fraction (..), negativeZero (..)
  , boxedFraction (..), boxedNegativeZero (..)
  , boxedFractionPair (..), boxedNegativeZeroPair (..) )

type family IsSigned (i :: Int#) :: Bool where
  IsSigned (-7#) = True
  IsSigned _ = False

type family IsUnsigned (w :: Word#) :: Bool where
  IsUnsigned 8## = True
  IsUnsigned _ = False

type family IsCharacter (c :: Char#) :: Bool where
  IsCharacter 'q'# = True

type family IsFraction (f :: Float#) :: Bool where
  IsFraction 1.5# = True

type family IsNegativeZero (d :: Double#) :: Bool where
  IsNegativeZero (-0.0##) = True
  IsNegativeZero _ = False

signedProof :: forall (b :: Bool). Proxy b -> IsSigned (signed b) :~: True
signedProof _ = Refl

unsignedProof :: forall (b :: Bool). Proxy b -> IsUnsigned (unsigned b) :~: True
unsignedProof _ = Refl

characterProof :: forall (b :: Bool). Proxy b -> IsCharacter (character b) :~: True
characterProof _ = Refl

floatProof :: forall (b :: Bool). Proxy b -> IsFraction (fraction b) :~: True
floatProof _ = Refl

doubleProof :: forall (b :: Bool). Proxy b -> IsNegativeZero (negativeZero b) :~: True
doubleProof _ = Refl

boxedFloatProof :: forall (b :: Bool). Proxy b -> boxedFraction b :~: (1.5 :: Float)
boxedFloatProof _ = Refl

boxedDoubleProof :: forall (b :: Bool). Proxy b -> boxedNegativeZero b :~: (-0.0 :: Double)
boxedDoubleProof _ = Refl

boxedFloatPairProof :: forall (b :: Bool). Proxy b -> boxedFractionPair b :~: '(b, (1.5 :: Float))
boxedFloatPairProof _ = Refl

boxedDoublePairProof :: forall (b :: Bool). Proxy b -> boxedNegativeZeroPair b :~: '((-0.0 :: Double), b)
boxedDoublePairProof _ = Refl

main :: IO ()
main = case ( signedProof @True Proxy, unsignedProof @False Proxy
            , characterProof @True Proxy, floatProof @False Proxy, doubleProof @True Proxy
            , boxedFloatProof @False Proxy, boxedDoubleProof @True Proxy
            , boxedFloatPairProof @True Proxy, boxedDoublePairProof @False Proxy ) of
  (Refl, Refl, Refl, Refl, Refl, Refl, Refl, Refl, Refl) ->
    print (I# (signed True), W# (unsigned False), C# (character True)
          , F# (fraction False), isNegativeZero (D# (negativeZero True)))
