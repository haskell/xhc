{-# LANGUAGE DependentTypes, ExtendedLiterals, GADTs, MagicHash, StandaloneKindSignatures, TypeFamilies #-}
{-# OPTIONS_GHC -O1 #-}

-- | Provider module exporting sized primitive type literals across .hi.
module SizedPrimTyLitProv where

import Data.Kind (Type)
import GHC.Exts
  ( Int8#, Int16#, Int32#, Int64#
  , Word8#, Word16#, Word32#, Word64# )

data ProxyI8  (x :: Int8#)   = ProxyI8
data ProxyI16 (x :: Int16#)  = ProxyI16
data ProxyI32 (x :: Int32#)  = ProxyI32
data ProxyI64 (x :: Int64#)  = ProxyI64
data ProxyW8  (x :: Word8#)  = ProxyW8
data ProxyW16 (x :: Word16#) = ProxyW16
data ProxyW32 (x :: Word32#) = ProxyW32
data ProxyW64 (x :: Word64#) = ProxyW64

type family IsZeroI8 (x :: Int8#) :: Bool where
  IsZeroI8 0#Int8 = True
  IsZeroI8 _      = False

type family IsZeroW8 (x :: Word8#) :: Bool where
  IsZeroW8 0#Word8 = True
  IsZeroW8 _       = False

type family IsMaxI16 (x :: Int16#) :: Bool where
  IsMaxI16 32767#Int16 = True
  IsMaxI16 _           = False

type family IsMaxW16 (x :: Word16#) :: Bool where
  IsMaxW16 65535#Word16 = True
  IsMaxW16 _            = False

type family IsMinI32 (x :: Int32#) :: Bool where
  IsMinI32 -2147483648#Int32 = True
  IsMinI32 _                 = False

type family IsMaxW32 (x :: Word32#) :: Bool where
  IsMaxW32 4294967295#Word32 = True
  IsMaxW32 _                 = False

type family IsMinI64 (x :: Int64#) :: Bool where
  IsMinI64 -9223372036854775808#Int64 = True
  IsMinI64 _                          = False

type family IsMaxW64 (x :: Word64#) :: Bool where
  IsMaxW64 18446744073709551615#Word64 = True
  IsMaxW64 _                           = False

data TagI8 :: Int8# -> Type where
  TagZeroI8 :: TagI8 0#Int8
  TagNegI8  :: TagI8 -1#Int8
  TagAnyI8  :: forall (x :: Int8#). TagI8 x

data TagW64 :: Word64# -> Type where
  TagMaxW64 :: TagW64 18446744073709551615#Word64
  TagAnyW64 :: forall (x :: Word64#). TagW64 x

type I8Alias :: Int8#
type I8Alias  = -128#Int8
type W8Alias :: Word8#
type W8Alias  = 255#Word8
type I16Alias :: Int16#
type I16Alias = -32768#Int16
type W16Alias :: Word16#
type W16Alias = 65535#Word16
type I32Alias :: Int32#
type I32Alias = -2147483648#Int32
type W32Alias :: Word32#
type W32Alias = 4294967295#Word32
type I64Alias :: Int64#
type I64Alias = -9223372036854775808#Int64
type W64Alias :: Word64#
type W64Alias = 18446744073709551615#Word64

wrapI8 :: ProxyI8 128#Int8 -> ProxyI8 -128#Int8
wrapI8 ProxyI8 = ProxyI8

wrapW8 :: ProxyW8 256#Word8 -> ProxyW8 0#Word8
wrapW8 ProxyW8 = ProxyW8

mkTagI8 :: TagI8 255#Int8
mkTagI8 = TagNegI8

constI8 :: Bool -> Int8#
constI8 _ = -128#Int8

constI16 :: Bool -> Int16#
constI16 _ = -32768#Int16

constI32 :: Bool -> Int32#
constI32 _ = -2147483648#Int32

constI64 :: Bool -> Int64#
constI64 _ = -9223372036854775808#Int64

constW8 :: Bool -> Word8#
constW8 _ = 255#Word8

constW16 :: Bool -> Word16#
constW16 _ = 65535#Word16

constW32 :: Bool -> Word32#
constW32 _ = 4294967295#Word32

constW64 :: Bool -> Word64#
constW64 _ = 18446744073709551615#Word64
