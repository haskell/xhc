{-# LANGUAGE DependentTypes, GADTs #-}
{-# OPTIONS_GHC -fwrite-source-equations #-}
module PacketControls (plainWitness, strictWitness (..)) where

import GHC.Sigma (Sigma (Pair))
import SigmaBasis (Packet)

plainWitness :: Packet -> Bool
plainWitness (Pair w _) = w

strictWitness :: Packet -> Bool
strictWitness (Pair w payload) = payload `seq` w
