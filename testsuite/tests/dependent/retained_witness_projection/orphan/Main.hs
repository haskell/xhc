{-# LANGUAGE DependentTypes, GADTs #-}
module Main (main) where

import GHC.Sigma (Sigma (Pair))
import PacketRules ()
import PacketWitness (packetWitness)
import SigmaBasis (Packet, Payload (On))

main :: IO ()
main = print (packetWitness (Pair True On :: Packet))
