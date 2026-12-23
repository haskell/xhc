{-# LANGUAGE DependentTypes, GADTs #-}
module PacketWrong (payloadByWrong) where

import GHC.Sigma (Sigma (Pair))
import PacketWitness (wrongWitness (..))
import SigmaBasis (Packet, Payload)

payloadByWrong :: foreach (packet :: Packet) -> Payload (wrongWitness packet)
payloadByWrong (Pair w payload) = payload
