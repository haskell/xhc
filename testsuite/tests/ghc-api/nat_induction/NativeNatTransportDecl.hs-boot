{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module NativeNatTransportDecl
  (transport, transportCopy, transportElements, transportNumeral, transportSuccessor,
   transportNested, tooLargeNumeral, alienZero,
   overlappingZero, programmatic, wrongStep, nonfinite, transportFiber, otherFiber,
   transportUnmatchable, transportDouble, transportReset, wrongPredecessor, hiddenStep, differentBase,
   transportList, discardedHead, wrongListTail, swappedFields,
   transportAssoc, blockedAssoc, refinedAssoc, partialAssoc, wrongParameterBase) where

import Data.Kind (Type)
import GHC.Matchability (U)
import GHC.TerminationMode (L)
import NativeNatSchema

transport :: forall (n %L :: Count) a. Cells (Append n 'Empty) a -> Cells n a
transportCopy :: forall (n %L :: Count) a. Cells (Append n 'Empty) a -> Cells (CopyCount n) a
transportElements :: forall (n %L :: Count) a. Elements a (Append n 'Empty) -> Elements a n
transportNumeral :: forall (n %L :: Count) a. Cells (Append n 0) a -> Cells n a
transportSuccessor :: forall (n %L :: Count) a. Cells (Append n 1) a -> Cells ('More n) a
transportNested :: forall (n %L :: Count) a. Cells ('More (Append n 1)) a -> Cells ('More ('More n)) a
tooLargeNumeral :: forall (n %L :: Count) a. Cells (Append n 33) a -> Cells n a
alienZero :: forall (n %L :: Count) a. Cells (Append n (FromNatural Count 0)) a -> Cells n a
overlappingZero :: forall (n %L :: OtherCount) a. OtherCells (AppendOther n 0) a -> OtherCells n a
programmatic :: forall (n :: Count) a. Cells (Append n 'Empty) a -> Cells n a
wrongStep :: forall (n %L :: Count) a. Cells (DoubleCount n) a -> Cells n a
nonfinite :: forall (n %L :: Count) a. Cells (StuckCount n) a -> Cells (StuckCopy n) a

transportFiber :: forall (n %L :: Count) (p :: Count -> Type). p (Append n 'Empty) -> p n
otherFiber :: forall (n %L :: Count) (p :: Count -> Type). p (Append n 'Empty) -> Cells n Bool

transportDouble :: forall (n %L :: Count) a. Cells (DoubleCount n) a -> Cells (DoubleCopy n) a
transportReset :: forall (n %L :: Count) a. Cells (Reset n) a -> Cells (ResetCopy n) a
wrongPredecessor :: forall (n %L :: Count) a. Cells (DoubleCount n) a -> Cells (WrongPredecessor n) a
hiddenStep :: forall (n %L :: Count) a. Cells (DoubleCount n) a -> Cells (HiddenStep n) a
differentBase :: forall (n %L :: Count) a. Cells (DoubleCount n) a -> Cells (OffsetDouble n) a

transportUnmatchable :: forall (n %L :: Count) (p :: Count %U -> Type). p (Append n 'Empty) -> p n
transportList :: forall (xs %L :: [Bool]) (p :: [Bool] -> Type). p (AppendBits xs '[]) -> p xs
discardedHead :: forall (xs %L :: [Bool]) (p :: [Bool] -> Type). p (DiscardBit xs) -> p xs
wrongListTail :: forall (xs %L :: [Bool]) (p :: [Bool] -> Type). p (WrongListTail xs) -> p xs
swappedFields :: forall (xs %L :: PairSpine) (p :: PairSpine -> Type). p (SwapFields xs) -> p xs

transportAssoc :: forall (n %L :: Count) (m %L :: Count) (k %L :: Count) a.
  Cells (Append (Append n m) k) a -> Cells (Append n (Append m k)) a

blockedAssoc :: forall (n %L :: Count) (m %L :: Count) (k %L :: Count) a.
  Cells (BlockedSum (BlockedSum n m) k) a -> Cells (BlockedSum n (BlockedSum m k)) a

refinedAssoc :: forall (n %L :: Count) (m %L :: Count) (k %L :: Count) a.
  Cells (RefinedSum (RefinedSum n m) k) a -> Cells (RefinedSum n (RefinedSum m k)) a

partialAssoc :: forall (n %L :: Count) (m %L :: Count) (k %L :: Count) a.
  Cells (PartialSum (PartialSum n m) k) a -> Cells (PartialSum n (PartialSum m k)) a

wrongParameterBase :: forall (n %L :: Count) (m %L :: Count) a.
  Cells (Append n ('More m)) a -> Cells ('More (Append n n)) a
