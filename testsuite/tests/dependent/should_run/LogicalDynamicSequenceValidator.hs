{-# LANGUAGE LogicalTypes #-}
module LogicalDynamicSequenceValidator (validateSequence) where

import Data.Foldable (toList)
import Data.Sequence (Seq)
import GHC.TerminationMode (L)
import LogicalContainerValidators (validateBits)
import LogicalDynamicSequenceRebuild (rebuildSequence)
import LogicalNewtypeFieldProvider (SequenceBox)

validateRows :: [[Bool]] -> ([[Bool]] %L -> Bool) -> Bool
validateRows rows next = case rows of
  [] -> next []
  row : rest -> validateBits row (\checked ->
    validateRows rest (\checkedRest -> next ((:) checked checkedRest)))

validateSequence :: Seq [Bool] -> (SequenceBox %L -> Bool) -> Bool
validateSequence input next =
  validateRows (toList input) (\rows -> next (rebuildSequence rows))
