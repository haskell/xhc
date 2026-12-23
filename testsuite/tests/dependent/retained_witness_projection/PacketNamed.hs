{-# LANGUAGE DependentTypes, GADTs #-}
module PacketNamed (payloadByNamed) where

import GHC.Sigma (Sigma (Pair))
import PacketWitness (packetWitness (..))
import SigmaBasis (Packet, Payload)

payloadByNamed :: foreach (packet :: Packet) -> Payload (packetWitness packet)
payloadByNamed (Pair w payload) = payload
