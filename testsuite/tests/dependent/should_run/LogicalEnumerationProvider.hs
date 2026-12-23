{-# LANGUAGE DependentTypes, LogicalTypes #-}
module LogicalEnumerationProvider
  ( Colour(..), Status(..), isRed, isLess, acceptsBool, paint, roundTrip
  , fromOrdinary, forward, Flags(..), Packet(..), acceptsPacket, fromBit
  , Nat(..), makeNat, partialPacket
  , maybeFlag, listFlag, nestedListFlag, partialFromMaybe, partialOptional
  ) where

import GHC.TerminationMode (L)

{-# NOINLINE partialOptional #-}
partialOptional :: Bool %L -> Maybe Bool
partialOptional value = Just (if value then True else error "partial optional field")

data Colour = Red | Green | Blue deriving Show
data Status = Ready | Blocked deriving Show

type Shade = Colour
type Outcome = Status

isRed :: Shade %L -> Bool
isRed colour = case colour of
  Red -> True
  _ -> False

isLess :: Ordering %L -> Bool
isLess ordering = case ordering of
  LT -> True
  _ -> False

acceptsBool :: Bool %L -> Bool
acceptsBool b = b

paint :: Bool %L -> Colour
paint b = if b then Green else Red

roundTrip :: Colour %L -> Colour
roundTrip c = c

{-# NOINLINE ordinaryResult #-}
ordinaryResult :: Colour -> Outcome
ordinaryResult Green = Ready
ordinaryResult _ = Blocked

fromOrdinary :: Colour %L -> Outcome
fromOrdinary c = ordinaryResult c

forward :: Colour %L -> Status
forward c = fromOrdinary c

data Flags = Flags Bool Bool
data Packet = Packet Flags Bool

acceptsPacket :: Packet %L -> Bool
acceptsPacket packet = case packet of
  Packet (Flags a b) c -> a && b && not c

fromBit :: Bool %L -> Bool
fromBit bit = acceptsPacket (Packet (Flags True bit) False)

data Nat = Zero | Succ Nat

makeNat :: Bool %L -> Nat
makeNat b = if b then Succ Zero else Zero

partialPacket :: Bool %L -> Packet
partialPacket b = Packet (Flags b (error "partial packet field")) False

{-# NOINLINE maybeFlag #-}
maybeFlag :: Maybe Bool %L -> Bool
maybeFlag flag = maybe False id flag

{-# NOINLINE listFlag #-}
listFlag :: [Bool] %L -> Bool
listFlag flags = case flags of
  b : _ -> b
  [] -> False

{-# NOINLINE nestedListFlag #-}
nestedListFlag :: [[Bool]] %L -> Bool
nestedListFlag lists = case lists of
  (b : _) : _ -> b
  _ -> False

{-# NOINLINE partialFromMaybe #-}
partialFromMaybe :: Maybe Bool %L -> Packet
partialFromMaybe flag =
  Packet (Flags (maybe False id flag) (error "partial packet field")) False
