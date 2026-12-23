{-# LANGUAGE DependentTypes, GADTs, PolyKinds, TypeFamilies, DataKinds #-}
module SynonymInferredMatchability where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import GHC.Matchability (Matchability (..))

type S :: forall {m :: Matchability}. (Bool %m -> Bool) -> Type
data S op where
  MkS :: forall {m :: Matchability} (op :: Bool %m -> Bool). S op

type SynT op = S op

type family Not (b :: Bool) :: Bool where
  Not 'True = 'False
  Not 'False = 'True

g :: SynT op -> Int
g MkS = 1

k :: Int
k = g (MkS :: S Not)

type P :: forall {m :: Matchability}. Proxy (Bool %m -> Bool) -> Type
data P op = MkP

type SynP op = P op

use :: forall {m :: Matchability} (op :: Proxy (Bool %m -> Bool)). SynP op -> Int
use MkP = 1

useU :: SynP ('Proxy :: Proxy (Bool %Unmatchable -> Bool)) -> Int
useU = use

type UseM (f :: Proxy (Bool %Matchable -> Bool) %Unmatchable -> Type) =
  f ('Proxy :: Proxy (Bool %Matchable -> Bool))

-- The expected kind of the partial synonym fixes its inferred index.
partialM :: UseM SynP -> P ('Proxy :: Proxy (Bool %Matchable -> Bool))
partialM x = x
