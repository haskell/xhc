{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, LogicalTypes #-}
{-# LANGUAGE ScopedTypeVariables, TypeApplications #-}
module LogicalContainerProvider (reportMap, reportSet, reportIntMap, reportIntSet, reportMaybe, observe) where

import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.TerminationMode (L)

data Tag (value :: k) = MapSeen | SetSeen | IntMapSeen | IntSetSeen | ObservationSeen

{-# NOINLINE erasedMap #-}
erasedMap :: forall (value %L :: Map.Map Bool [Bool]). Tag value
erasedMap = MapSeen

{-# NOINLINE erasedSet #-}
erasedSet :: forall (value %L :: Set.Set [Bool]). Tag value
erasedSet = SetSeen

{-# NOINLINE erasedIntMap #-}
erasedIntMap :: forall (value %L :: IntMap.IntMap [Bool]). Tag value
erasedIntMap = IntMapSeen

{-# NOINLINE erasedIntSet #-}
erasedIntSet :: forall (value %L :: IntSet.IntSet). Tag value
erasedIntSet = IntSetSeen

{-# NOINLINE erasedObservation #-}
erasedObservation :: forall (value %L :: Bool). Tag value
erasedObservation = ObservationSeen

{-# NOINLINE consume #-}
consume :: forall {k} (value :: k). Tag value -> Bool
consume _ = True

reportMap :: Map.Map Bool [Bool] %L -> Bool
reportMap value = consume @value (erasedMap @value)

reportSet :: Set.Set [Bool] %L -> Bool
reportSet value = consume @value (erasedSet @value)

reportIntMap :: IntMap.IntMap [Bool] %L -> Bool
reportIntMap value = consume @value (erasedIntMap @value)

reportIntSet :: IntSet.IntSet %L -> Bool
reportIntSet value = consume @value (erasedIntSet @value)

observe :: Bool %L -> Maybe Bool
observe value = Just (consume @value (erasedObservation @value))

reportMaybe :: Maybe Bool %L -> Bool
reportMaybe value = case value of
  Just bit -> bit
  Nothing -> False
