{-# LANGUAGE LinearTypes, NoModifiers #-}
module NativePercentArrowNoModifiers where
import GHC.Matchability (U)
type Bad = Int %U -> Bool
