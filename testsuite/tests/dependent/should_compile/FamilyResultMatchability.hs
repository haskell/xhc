{-# LANGUAGE DataKinds, DependentTypes, GADTs, PolyKinds, TypeFamilies #-}
module FamilyResultMatchability where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import GHC.Matchability (Matchability (..))

type P :: forall {m :: Matchability}. Proxy (Bool %m -> Bool) -> Type
data P op = MkP

type family Result (m :: Matchability) (op :: Proxy (Bool %m -> Bool)) :: P op

type U = Result Unmatchable ('Proxy :: Proxy (Bool %Unmatchable -> Bool))
type M = Result Matchable ('Proxy :: Proxy (Bool %Matchable -> Bool))
