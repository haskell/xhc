{-# LANGUAGE DependentTypes, GADTs #-}
module Main (main) where

import GHC.Sigma (Sigma (Pair))
import PacketNamed (payloadByNamed)
import PacketWired (payloadByCase, payloadBySecond)
import PacketWitness (packetWitness, wrongWitness)
import SigmaBasis (Packet, Payload (..))

inspect :: Payload w -> Bool
inspect Off = False
inspect On = True

main :: IO ()
main = print (packetWitness (Pair False (error "unused payload") :: Packet),
              wrongWitness (Pair True On :: Packet),
              inspect (payloadByCase (Pair True On :: Packet)),
              inspect (payloadBySecond (Pair False Off :: Packet)),
              inspect (payloadByNamed (Pair True On :: Packet)))
