{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, GADTs, ScopedTypeVariables, TypeApplications #-}
module Main (main) where

import GHC.TerminationMode (L)
import NativeNatProvider (transport)
import NativeNatSchema (Append, Cells(..), Count(..))

{-# NOINLINE first #-}
first :: forall (n %L :: Count) a. Cells (Append n 'Empty) a -> Cells n a
first = transport @n @a

{-# NOINLINE second #-}
second :: forall (n %L :: Count) a. Cells (Append n 'Empty) a -> Cells n a
second = local @n @a
  where
    local :: forall (n %L :: Count) a. Cells (Append n 'Empty) a -> Cells n a
    local = transport @n @a

main :: IO ()
main = do
  let one = first @('More 'Empty) @Int (Layer 6 None)
      two = second @('More ('More 'Empty)) @Int (Layer 7 (Layer 8 None))
  case (one, two) of
    (Layer a None, Layer b (Layer c None)) -> print (a, b, c)
