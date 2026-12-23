{-# LANGUAGE NoDependentTypes #-}
module NativePromotedSugarDisabled where

type Choice b = if b then Int else Char
