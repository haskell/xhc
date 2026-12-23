{-# LANGUAGE DependentTypes, GADTs #-}
module PacketWitness (packetWitness (..)) where

import GHC.Sigma (Sigma (Pair))
import SigmaBasis (Packet)

{-# NOINLINE packetWitness #-}
packetWitness :: Packet -> Bool
packetWitness (Pair w _) = w
