{-# LANGUAGE DependentTypes, MagicHash, UnboxedSums #-}
module TypePromotedUnboxedSumPrint where

type Left = (# True {- payload -} | #)
type Middle = (# | {- middle arm -} 7#
                | #)
type Right = (# | False {- right arm -} #)
type Ordinary = (# Bool | {- second field -} Int #)
