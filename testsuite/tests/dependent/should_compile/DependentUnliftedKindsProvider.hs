{-# LANGUAGE DependentTypes, MagicHash, NoListTuplePuns, TypeFamilies, UnboxedTuples #-}
module DependentUnliftedKindsProvider
  ( IsZero
  , IsZeroW
  , IsA
  , UnboxInt
  , BoxInt
  , EscapeChar
  , IdByteArray
  , IdAddr
  , ProxyInt (..)
  , ProxyWord (..)
  , ProxyChar (..)
  , GInt (..)
  , UbxPair
  , FstIntBool
  , SndIntBool
  , acceptAnyInt
  , acceptAnyWordChar
  , isZeroG
  ) where

import Data.Kind (Type)
import GHC.Exts (Addr#, ByteArray#, Char (C#), Char#, Int (I#), Int#, Word#)

type family IsZero (x :: Int#) :: Bool where
  IsZero 0# = True
  IsZero _ = False

type IsZeroW :: Word# -> Bool
type family IsZeroW w where
  IsZeroW 0## = True
  IsZeroW _ = False

type IsA :: Char# -> Bool
type family IsA c where
  IsA 'a'# = True
  IsA _ = False

type UnboxInt :: Int -> Int#
type family UnboxInt n where
  UnboxInt (I# x) = x

type BoxInt :: Int# -> Int
type family BoxInt x where
  BoxInt x = I# x

type EscapeChar :: Char -> Char#
type family EscapeChar c where
  EscapeChar (C# x) = x

type family IdByteArray (b :: ByteArray#) :: ByteArray# where
  IdByteArray b = b

type family IdAddr (a :: Addr#) :: Addr# where
  IdAddr a = a

data ProxyInt (x :: Int#) = ProxyInt
data ProxyWord (w :: Word#) = ProxyWord
data ProxyChar (c :: Char#) = ProxyChar

data GInt :: Int# -> Type where
  MkGZero :: GInt 0#
  MkGAny :: forall (x :: Int#). GInt x

type UbxPair :: (# Int#, Bool #)
type UbxPair = (# 0#, True #)

type FstIntBool :: (# Int#, Bool #) -> Int#
type family FstIntBool p where
  FstIntBool (# x, _ #) = x

type SndIntBool :: (# Int#, Bool #) -> Bool
type family SndIntBool p where
  SndIntBool (# _, y #) = y

acceptAnyInt :: forall (x :: Int#). ProxyInt x -> Bool
acceptAnyInt ProxyInt = True

acceptAnyWordChar :: forall (w :: Word#) (c :: Char#). ProxyWord w -> ProxyChar c -> Bool
acceptAnyWordChar ProxyWord ProxyChar = True

isZeroG :: forall (x :: Int#). GInt x -> Bool
isZeroG MkGZero = True
isZeroG MkGAny = False
