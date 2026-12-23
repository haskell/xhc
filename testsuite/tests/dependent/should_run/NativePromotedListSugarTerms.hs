{-# LANGUAGE Haskell2010, NoDependentTypes #-}
module NativePromotedListSugarTerms
  (observeRanges, observeComprehensions, observeSelected) where

observeRanges :: Bool -> ([Bool], [Bool], [Bool])
observeRanges low = ([low .. True], [True, low .. low], [True .. low])

observeComprehensions :: Bool -> [Maybe Bool] -> ([Bool], [Bool])
observeComprehensions chosen input =
  ([chosen | Just selected <- input, selected],
   [x | row <- [[False,True], [False]], x <- row, x])

observeSelected :: Bool -> ([Bool], [Bool])
observeSelected low =
  ([b | b <- [low .. True], b], concatMap keepTrue [low .. True])
  where
    keepTrue True  = [True]
    keepTrue False = []
