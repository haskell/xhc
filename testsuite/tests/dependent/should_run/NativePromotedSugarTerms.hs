{-# LANGUAGE Haskell2010, LambdaCase, NoDependentTypes #-}
module NativePromotedSugarTerms (observeTerms) where

import Numeric.Natural (Natural)

observeTerms :: Bool -> (Bool, [Bool], Natural, Bool, Bool)
observeTerms flag =
  ( if flag then error "unused If branch" else True
  , (True :) [flag]
  , (+ 1) (2 :: Natural)
  , (\case { True -> False; False -> True }) flag
  , (\cases { True x -> x; False _ -> False }) (not flag) True
  )
