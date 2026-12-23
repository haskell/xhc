{-# LANGUAGE Logical #-}
module LogicalBoolObservationProvider (Result, report, reportAlias, unary) where

import GHC.TerminationMode (L, P)
import LogicalBoolObservationTypes (Result)

report :: Bool %L -> Bool %P -> Bool
report _logical _other = True

reportAlias :: Bool %L -> Result
reportAlias _logical _other = True

unary :: Bool %L -> Bool
unary _logical = True
