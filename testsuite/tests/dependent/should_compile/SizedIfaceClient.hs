{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs #-}
module SizedIfaceClient where

import GHC.Size
import SizedIfaceProvider

-- Cross-module coerceSize verifies that AlgTyCon SizeVariance and DataFixpoint
-- persisted across .hi serialization.
{-# TOTAL widenImported #-}
widenImported :: forall (i :: Size) (j :: Size) a. (i <=# j) => SList i a -> SList j a
widenImported = coerceSize

{-# TOTAL narrowImported #-}
narrowImported :: forall (i :: Size) (j :: Size) a. (j <=# i) => Stream i a -> Stream j a
narrowImported = coerceSize

-- Cross-module sized recursion + imported TOTAL/Productive verdicts
{-# TOTAL mapImportedStream #-}
mapImportedStream :: forall (i :: Size) a b. (a -> b) -> Stream i a -> Stream i b
mapImportedStream f s =
  MkStream (f (headS s)) (delay (\ @j -> mapImportedStream @j f (tailS @i @j s)))

{-# TOTAL useImported #-}
useImported :: forall (i :: Size) a. a -> Stream i a
useImported x = mapImportedStream @i (\y -> y) (repeatS @i x)

{-# TOTAL emptyImported #-}
emptyImported :: SList Size0 a -> Int
emptyImported SNil = 0
