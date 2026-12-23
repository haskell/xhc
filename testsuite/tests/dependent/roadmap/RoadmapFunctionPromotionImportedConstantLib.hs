-- Library module for the test RoadmapFunctionPromotionImportedConstant.
{-# LANGUAGE DependentTypes #-}
module RoadmapFunctionPromotionImportedConstantLib where

data Nat = Z | S Nat

two :: Nat
two = S (S Z)
