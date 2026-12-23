{-# LANGUAGE DependentTypes, GADTs #-}
module PacketWired (payloadByCase, payloadBySecond) where

import GHC.Sigma (Sigma (Pair), first (..), second)
import SigmaBasis (Packet, Payload)

payloadByCase :: foreach (packet :: Packet) -> Payload (first packet)
payloadByCase packet = case packet of Pair w payload -> payload

payloadBySecond :: foreach (packet :: Packet) -> Payload (first packet)
payloadBySecond packet = second packet
