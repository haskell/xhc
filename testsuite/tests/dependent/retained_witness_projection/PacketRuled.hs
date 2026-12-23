{-# LANGUAGE DependentTypes, GADTs #-}
{-# OPTIONS_GHC -fwrite-source-equations -fenable-rewrite-rules -Wno-inline-rule-shadowing #-}
module PacketRuled (ruledWitness (..)) where

import GHC.Sigma (Sigma (Pair))
import SigmaBasis (Packet)

ruledWitness :: Packet -> Bool
ruledWitness (Pair w _) = w
{-# RULES "ruledWitness" forall p. ruledWitness p = False #-}
