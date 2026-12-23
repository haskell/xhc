{-# LANGUAGE DependentTypes, DataKinds, GADTs #-}
-- A cyclic newtype is not a closed newtype domain for retained results or
-- dependent records.
module NativeNewtypeCyclicResultFail where

import Data.Proxy (Proxy (..))

newtype Loop = MkLoop Loop

data R (x :: Loop) where
  MkR :: foreach (x :: Loop) -> R x

data BadRec = MkBadRec
  { badLoop :: Loop
  , badProxy :: Proxy badLoop
  }
