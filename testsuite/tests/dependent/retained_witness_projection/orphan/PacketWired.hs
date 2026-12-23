{-# LANGUAGE DependentTypes, GADTs #-}
module PacketWired (payloadByWired) where

import GHC.Sigma (Sigma (Pair), first (..))
import PacketRules ()
import SigmaBasis (Packet, Payload)

payloadByWired :: foreach (packet :: Packet) -> Payload (first packet)
payloadByWired (Pair _ payload) = payload
