{-# LANGUAGE DependentTypes, SizedTypes, LogicalTypes, ScopedTypeVariables, TypeApplications, GADTs #-}
module Main where

import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))
import GHC.Size
import SizedAndLogicalProvider

type S1 = SizeUp Size0
type S2 = SizeUp S1

sample :: SList (Fin S2) Bool
sample = SCons @(Fin S2) @S1 True (SCons @(Fin S1) @Size0 False SNil)

checked :: forall (m %L :: Maybe Bool). Proxy m
checked = Proxy

erasedNested :: forall (b %L :: Bool). Proxy (copyL (notL b))
erasedNested = checked @(copyL (notL b))

takesMaybe :: Maybe Bool %L -> Bool
takesMaybe mb = case mb of
  Nothing -> False
  Just b  -> b

useLogical :: Bool %L -> Bool
useLogical b = takesMaybe (copyL (notL b))

main :: IO ()
main = do
  let widened :: SList Infty Bool
      widened = widenList @S2 sample
  print (lengthS widened)
  let st :: Stream Infty Bool
      st = repeatInf (invertProof True)
  print (shead st, shead (tailInf st))
  case notNotL True of
    Refl -> print (useLogical False, erasedNested @'True)
