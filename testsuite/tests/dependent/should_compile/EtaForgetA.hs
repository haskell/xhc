{-# LANGUAGE DependentTypes #-}
module EtaForgetA where

import EtaForgetBase

type NA = FNode S (FLeaf @Z)
type KA (b :: Bool) = k S b
type PA (b :: Bool) = k (P Z) b
