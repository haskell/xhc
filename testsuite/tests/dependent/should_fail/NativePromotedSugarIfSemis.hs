{-# LANGUAGE DependentTypes, NoDoAndIfThenElse #-}
module NativePromotedSugarIfSemis where

type Choice = if True; then Int; else Char
