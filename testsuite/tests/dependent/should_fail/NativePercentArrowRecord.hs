{-# LANGUAGE Modifiers, NoDependentTypes #-}
module NativePercentArrowRecord where
import GHC.Matchability (M)
data R = R { unR %M :: Int }
