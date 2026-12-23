{-# LANGUAGE DependentTypes #-}
module EtaForgetB where

import EtaForgetBase

type NB = FNode S (FLeaf @Z)
type KB (b :: Bool) = k S b
type PB (b :: Bool) = k (P Z) b
