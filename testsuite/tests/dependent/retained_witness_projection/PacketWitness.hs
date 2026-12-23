{-# LANGUAGE DependentTypes, GADTs #-}
{-# OPTIONS_GHC -fwrite-source-equations #-}
module PacketWitness (packetWitness (..), wrongWitness (..)) where

import GHC.Sigma (Sigma (Pair))
import SigmaBasis (Packet)

packetWitness :: Packet -> Bool
packetWitness (Pair w _) = w

wrongWitness :: Packet -> Bool
wrongWitness (Pair _ _) = False
