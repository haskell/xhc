{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Main (main) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L)
import NatNativeBoxedAssoc (assoc)
import NatNativeSuccRight (succRight)
import NativeNatSchema (Append, Count(..))

{-# NOINLINE observe #-}
observe ::
  forall (n %L :: Count) (m %L :: Count) (k %L :: Count).
  Append (Append n m) k :~: Append n (Append m k)
observe = assoc @n @m @k

{-# NOINLINE observeSucc #-}
observeSucc :: forall (n %L :: Count) (m %L :: Count).
  Append n ('More m) :~: 'More (Append n m)
observeSucc = succRight @n @m

main :: IO ()
main =
  let proof = observe @('More 'Empty) @'Empty @('More 'Empty)
      successor = observeSucc @('More 'Empty) @'Empty
  in case proof of
       Refl -> case successor of Refl -> putStrLn "Refl"
