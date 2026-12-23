{-# LANGUAGE DependentTypes, MagicHash, NoListTuplePuns, TypeFamilies, UnboxedTuples #-}
module DependentUnliftedKinds where

import Data.Type.Equality ((:~:) (Refl))
import DependentUnliftedKindsProvider
import GHC.Exts (Char (C#), Int (I#))

tIsZero0 :: IsZero 0# :~: True
tIsZero0 = Refl

tIsZero1 :: IsZero 1# :~: False
tIsZero1 = Refl

tIsZeroNeg :: IsZero (-1#) :~: False
tIsZeroNeg = Refl

tIsZeroW0 :: IsZeroW 0## :~: True
tIsZeroW0 = Refl

tIsZeroW1 :: IsZeroW 1## :~: False
tIsZeroW1 = Refl

tIsAHit :: IsA 'a'# :~: True
tIsAHit = Refl

tIsAMiss :: IsA 'b'# :~: False
tIsAMiss = Refl

tRoundTripInt :: BoxInt (UnboxInt 7) :~: 7
tRoundTripInt = Refl

tRoundTripChar :: C# (EscapeChar 'z') :~: 'z'
tRoundTripChar = Refl

tUbxFst :: BoxInt (FstIntBool UbxPair) :~: I# 0#
tUbxFst = Refl

tUbxSnd :: SndIntBool UbxPair :~: True
tUbxSnd = Refl

useImported :: Bool
useImported =
  acceptAnyInt (ProxyInt :: ProxyInt 0#)
    && acceptAnyWordChar (ProxyWord :: ProxyWord 3##) (ProxyChar :: ProxyChar 'a'#)
    && isZeroG MkGZero
    && isZeroG (MkGAny :: GInt 5#)
