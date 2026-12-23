{-# LANGUAGE DependentTypes, GADTs #-}
module RetainedConstantOperandLib (N (..), P (..), checkP, plain, late) where

data N = Z | S N

data P (k :: N) (n :: N) where
  PZ :: P k Z
  PS :: P k n -> P (S k) (S n)

checkP :: foreach (k :: N) (n :: N) -> Maybe (P k n)
checkP _ Z = Just PZ
checkP (S k) (S n) = case checkP k n of
  Nothing -> Nothing
  Just p -> Just (PS p)
checkP Z (S _) = Nothing

plain :: N
plain = Z

-- GHC inlines this constant only in the last Simplifier phase.
late :: N
late = Z
{-# INLINE [0] late #-}
