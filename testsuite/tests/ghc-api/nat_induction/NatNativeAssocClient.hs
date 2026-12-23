{-# LANGUAGE DependentTypes, LogicalTypes, GADTs #-}
module Main (main) where

import GHC.TerminationMode (L)
import NatNativeAssocTransport (transport)
import NativeNatSchema (Append, Cells(..), Count(..))

values :: Cells n Int -> [Int]
values None = []
values (Layer x rest) = x : values rest

{-# NOINLINE relay #-}
relay ::
  forall (n %L :: Count) (m %L :: Count) (k %L :: Count).
  Cells (Append (Append n m) k) Int -> Cells (Append n (Append m k)) Int
relay = transport @n @m @k @Int

main :: IO ()
main = print (values (relay @('More 'Empty) @'Empty @('More 'Empty) (Layer 7 (Layer 8 None))))
