{-# LANGUAGE DependentTypes, NoLambdaCase #-}
module NativePromotedSugarNoLambdaCase where

type Negate b = (\case { True -> False; False -> True }) b
