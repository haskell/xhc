{-# LANGUAGE Modifiers #-}
module NativePercentArrowDuplicate where
import GHC.Matchability (M, U)
type Bad = Int %M %U -> Bool
