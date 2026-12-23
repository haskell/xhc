{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, GADTs, ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
module Main (main) where

import GHC.TerminationMode (L)
import NativeNatSchema (Cells(..), Count(..), DoubleCount, DoubleCopy)
import NatNativeDoubleTransport (transport)

{-# NOINLINE relay #-}
relay :: forall (n %L :: Count) a. Cells (DoubleCount n) a -> Cells (DoubleCopy n) a
relay = transport @n @a

main :: IO ()
main = case relay @('More 'Empty) (Layer (17 :: Int) (Layer 19 None)) of
  Layer first (Layer second None) -> print (first, second)
