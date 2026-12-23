{-# LANGUAGE DependentTypes #-}
module Caller (forward (..), forwardSwap (..)) where

import Callee (Ix, Out, OutPair, produce (..), producePair (..))

forward :: foreach (b :: Bool) -> Ix b -> Out b
forward b v = produce @b v

forwardSwap :: foreach (b :: Bool) -> Ix b -> Ix b -> OutPair b
forwardSwap b x y = producePair @b y x
