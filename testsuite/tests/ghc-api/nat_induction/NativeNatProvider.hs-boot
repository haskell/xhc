{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module NativeNatProvider (transport) where

import GHC.TerminationMode (L)
import NativeNatSchema (Append, Cells, Count(Empty))

transport :: forall (n %L :: Count) a. Cells (Append n 'Empty) a -> Cells n a
