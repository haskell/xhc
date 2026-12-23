{-# LANGUAGE DependentTypes, GADTs #-}
module PacketOther where

import Data.Kind (Type)
import GHC.Sigma (Sigma (Pair))
import PacketWitness (packetWitness (..))

data OtherPayload :: Bool -> Type where
    OtherOff :: OtherPayload False
    OtherOn :: OtherPayload True

type OtherPacket = some (w :: Bool) | OtherPayload w

payloadByForeignWitness :: foreach (packet :: OtherPacket) -> OtherPayload (packetWitness packet)
payloadByForeignWitness (Pair _ payload) = payload
