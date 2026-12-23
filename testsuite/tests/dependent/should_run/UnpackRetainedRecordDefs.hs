{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeOperators #-}
module UnpackRetainedRecordDefs where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

natToInt :: Nat -> Int
natToInt Z     = 0
natToInt (S n) = 1 + natToInt n

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vlen :: Vec n a -> Int
vlen VNil      = 0
vlen (_ :> xs) = 1 + vlen xs

mapVec :: (a -> b) -> Vec n a -> Vec n b
mapVec _ VNil      = VNil
mapVec f (x :> xs) = f x :> mapVec f xs

vecToList :: Vec n a -> [a]
vecToList VNil      = []
vecToList (x :> xs) = x : vecToList xs

sameLenZip :: Vec n a -> Vec n b -> [(a, b)]
sameLenZip VNil      VNil      = []
sameLenZip (x :> xs) (y :> ys) = (x, y) : sameLenZip xs ys

-- Single-constructor dependent record with 1-slot, 2-slot, 0-slot, and
-- auto-unboxed strict ordinary fields.
data Rec = MkRec
  { rlen   :: Nat
  , rvec   :: Vec rlen Char
  , rcount :: {-# UNPACK #-} !Int
  , rpair  :: {-# UNPACK #-} !(Int, Bool)
  , runit  :: {-# UNPACK #-} !()
  , rauto  :: !Int
  }

data Outer = MkOuter
  { oTag   :: {-# UNPACK #-} !Int
  , oInner :: Rec
  }

-- Parameterized dependent record with an unpacked ordinary field.
data Cols a = MkCols
  { clen :: Nat
  , cvec :: Vec clen a
  , ctag :: {-# UNPACK #-} !Int
  }

-- Multi-constructor dependent record mixing a lazy constructor and an
-- unpacked constructor sharing the witness and dependent payload fields.
data MultiRec
  = MA
      { mlen :: Nat
      , mvec :: Vec mlen Char
      }
  | MB
      { mlen   :: Nat
      , mvec   :: Vec mlen Char
      , mcount :: {-# UNPACK #-} !Int
      , mpair  :: {-# UNPACK #-} !(Int, Bool)
      }
  | MC
      { mlen  :: Nat
      , mvec  :: Vec mlen Char
      , mlazy :: Int
      }

-- Dependent record combining an unpacked nominal equality field
-- with an unpacked ordinary Int field.
data EqRec (a :: Type) (b :: Type) = MkEqRec
  { eqLen   :: Nat
  , eqVec   :: Vec eqLen Char
  , eqProof :: {-# UNPACK #-} !(a :~: b)
  , eqCount :: {-# UNPACK #-} !Int
  }

-- Provider-side dependent function matching on Rec.
zipWithRec :: foreach (r :: Rec) -> Vec (rlen r) Char -> String
zipWithRec (MkRec _ v c _ _ _) w = show (sameLenZip v w) ++ ":" ++ show c

-- Provider-side dependent case on Rec.
caseRec :: foreach (r :: Rec) -> Vec (rlen r) Char -> String
caseRec r w = case r of
  MkRec _ v c pr _ a -> show (sameLenZip v w) ++ ":" ++ show (c + fst pr + a)

-- Provider-side ordinary pattern match unpacking nested tuple and unit fields.
matchNested :: Rec -> Int
matchNested (MkRec n v c (p, _) () a) = natToInt n + vlen v + c + p + a

-- Provider-side helper using the equality field on EqRec.
useEqRec :: EqRec a b -> a -> (String, b, Int)
useEqRec (MkEqRec _ v Refl c) x = (vecToList v, x, c)

-- Provider-side dependent match across lazy and unpacked constructors of MultiRec.
zipMulti :: foreach (r :: MultiRec) -> Vec (mlen r) Char -> String
zipMulti (MA _ v)     w = show (sameLenZip v w)
zipMulti (MB _ v c _) w = show (sameLenZip v w) ++ ":" ++ show c
zipMulti (MC _ v k)   w = show (sameLenZip v w) ++ ":" ++ show k
