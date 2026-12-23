{-# LANGUAGE DataKinds, GADTs, TypeFamilies, TypeOperators, UndecidableInstances #-}
module NativeNatSchema where

import Data.Kind (Type)
import GHC.TypeNats (Nat)
import qualified GHC.TypeNats.Experimental as N

data Count = Empty | More Count

data Cells (n :: Count) a where
  None :: Cells 'Empty a
  Layer :: a -> Cells n a -> Cells ('More n) a

data Elements a (n :: Count) where
  NoElements :: Elements a 'Empty
  Element :: a -> Elements a n -> Elements a ('More n)

type family Append (n :: Count) (m :: Count) :: Count where
  Append 'Empty m = m
  Append ('More n) m = 'More (Append n m)

type family BlockedSum (n :: Count) (m :: Count) :: Count

type family RefinedSum (n :: Count) (m :: Count) :: Count where
  RefinedSum 'Empty m = m
  RefinedSum ('More n) 'Empty = 'More (RefinedSum n 'Empty)

type family PartialSum (n :: Count) (m :: Count) :: Count where
  PartialSum 'Empty m = m

type family FromCount (n :: Nat) :: Count where
  FromCount 0 = 'Empty
  FromCount 1 = 'More 'Empty

type instance N.FromNatural Count n = FromCount n

type family FromNatural (target :: Type) (n :: Nat) :: target
type instance FromNatural Count 0 = 'Empty

data OtherCount = OtherEmpty | OtherMore OtherCount

data OtherCells (n :: OtherCount) a where
  NoOtherCells :: OtherCells 'OtherEmpty a
  OtherLayer :: a -> OtherCells n a -> OtherCells ('OtherMore n) a

type family AppendOther (n :: OtherCount) (m :: OtherCount) :: OtherCount where
  AppendOther 'OtherEmpty m = m
  AppendOther ('OtherMore n) m = 'OtherMore (AppendOther n m)

-- Both equations are compatible. The native checker requires one match.
type instance N.FromNatural OtherCount n = 'OtherEmpty
type instance N.FromNatural OtherCount 0 = 'OtherEmpty

type family CopyCount (n :: Count) :: Count where
  CopyCount 'Empty = 'Empty
  CopyCount ('More n) = 'More (CopyCount n)

type family DoubleCount (n :: Count) :: Count where
  DoubleCount 'Empty = 'Empty
  DoubleCount ('More n) = 'More ('More (DoubleCount n))

type family DoubleCopy (n :: Count) :: Count where
  DoubleCopy 'Empty = 'Empty
  DoubleCopy ('More n) = 'More ('More (DoubleCopy n))

type family Reset (n :: Count) :: Count where
  Reset 'Empty = 'Empty
  Reset ('More n) = Reset n

type family ResetCopy (n :: Count) :: Count where
  ResetCopy 'Empty = 'Empty
  ResetCopy ('More n) = ResetCopy n

type family WrongPredecessor (n :: Count) :: Count where
  WrongPredecessor 'Empty = 'Empty
  WrongPredecessor ('More n) = 'More ('More (WrongPredecessor 'Empty))

type family DelayCount (n :: Count) :: Count where
  DelayCount n = n

type family HiddenStep (n :: Count) :: Count where
  HiddenStep 'Empty = 'Empty
  HiddenStep ('More n) = 'More ('More (DelayCount (HiddenStep n)))

type family OffsetDouble (n :: Count) :: Count where
  OffsetDouble 'Empty = 'More 'Empty
  OffsetDouble ('More n) = 'More ('More (OffsetDouble n))

type family StuckCount (n :: Count) :: Count where
  StuckCount 'Empty = StuckCount 'Empty
  StuckCount ('More n) = 'More (StuckCount n)

type family StuckCopy (n :: Count) :: Count where
  StuckCopy 'Empty = StuckCount 'Empty
  StuckCopy ('More n) = 'More (StuckCopy n)

type family AppendBits (xs :: [Bool]) (ys :: [Bool]) :: [Bool] where
  AppendBits '[] ys = ys
  AppendBits (bit ': xs) ys = bit ': AppendBits xs ys

type family DiscardBit (xs :: [Bool]) :: [Bool] where
  DiscardBit '[] = '[]
  DiscardBit (bit ': xs) = DiscardBit xs

type family DropBits (xs :: [Bool]) :: [Bool] where
  DropBits '[] = '[]
  DropBits (bit ': xs) = DropBits xs

type family WrongListTail (xs :: [Bool]) :: [Bool] where
  WrongListTail '[] = '[]
  WrongListTail (bit ': xs) = bit ': WrongListTail '[]

data PairSpine = PairEnd | PairStep Bool Bool PairSpine

type family SwapFields (xs :: PairSpine) :: PairSpine where
  SwapFields 'PairEnd = 'PairEnd
  SwapFields ('PairStep a b xs) = 'PairStep b a (SwapFields xs)
