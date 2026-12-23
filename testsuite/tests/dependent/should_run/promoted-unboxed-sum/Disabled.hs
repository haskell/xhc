{-# LANGUAGE NoDependentTypes, UnboxedSums #-}
module Disabled where

type LeftTrue :: (# Bool | Bool #)
type LeftTrue = (# True | #)
