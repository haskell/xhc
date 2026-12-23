{-# LANGUAGE DependentTypes #-}
module EtaForgetLambda where

import EtaForgetBase

type NL = FNode (\x -> S x) (FLeaf @Z)
type KL (b :: Bool) = k (\x -> S x) b
