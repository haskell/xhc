{-# LANGUAGE DependentTypes, GADTs #-}
module SigmaBasis (Packet, Payload (..)) where

import Data.Kind (Type)
import GHC.Sigma (Sigma)

data Payload :: Bool -> Type where
    Off :: Payload False
    On :: Payload True

type Packet = some (w :: Bool) | Payload w
