{-# LANGUAGE DependentTypes, GADTs #-}
module PacketNamed (payloadByNamed) where

import GHC.Sigma (Sigma (Pair))
import PacketRules ()
import PacketWitness (packetWitness (..))
import SigmaBasis (Packet, Payload)

payloadByNamed :: foreach (packet :: Packet) -> Payload (packetWitness packet)
payloadByNamed (Pair _ payload) = payload
