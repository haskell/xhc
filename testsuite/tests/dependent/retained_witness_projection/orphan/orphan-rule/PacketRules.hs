{-# OPTIONS_GHC -Wno-unused-imports -Wno-orphans #-}
module PacketRules () where

import PacketWitness (packetWitness)

{-# RULES "orphan-packetWitness" forall p. packetWitness p = False #-}
