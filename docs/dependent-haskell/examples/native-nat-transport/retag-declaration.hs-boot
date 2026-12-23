{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module Sample.Transport (retag) where

import GHC.TerminationMode (L)
import Sample.Rows (Join, Length(Start), Row)

retag :: forall (n %L :: Length) a. Row (Join n 'Start) a -> Row n a
