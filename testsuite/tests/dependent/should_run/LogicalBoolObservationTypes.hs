{-# LANGUAGE LogicalTypes #-}
module LogicalBoolObservationTypes (Result) where

import GHC.TerminationMode (P)

type Result = Bool %P -> Bool
