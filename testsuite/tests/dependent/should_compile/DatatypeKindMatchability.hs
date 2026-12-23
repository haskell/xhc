{-# LANGUAGE DependentTypes, GADTs #-}

-- The kind of a datatype quantifies over a matchability. A supplied
-- argument of the datatype has a kind that mentions the matchability, so
-- the argument fixes it. GHC does not use the default Unmatchable.
module DatatypeKindMatchability where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import GHC.Matchability (Matchability)

-- A specified matchability that the result type does not apply.
type S :: forall (m :: Matchability). (Bool %m -> Bool) -> Type
data S op where
  MkS :: forall (m :: Matchability) (op :: Bool %m -> Bool). S op

-- A type application still supplies the matchability.
data SA op where
  MkSA :: forall (m :: Matchability) (op :: Bool %m -> Bool). S @m op -> SA op

-- An arrow under a type constructor.
type P :: forall {m :: Matchability}. Proxy (Bool %m -> Bool) -> Type
data P op where
  MkP :: forall {m :: Matchability} (op :: Proxy (Bool %m -> Bool)). P op

-- The same shapes in the signature of a function.
fS :: forall (m :: Matchability) (op :: Bool %m -> Bool). S op -> Int
fS MkS = 1

fP :: forall {m :: Matchability} (op :: Proxy (Bool %m -> Bool)). P op -> Int
fP MkP = 1

-- A partial application keeps its kind.
type SynS = S
type SynP = P

-- No kind signature: GHC infers the kind of Box.
data Box p = Box (P p)

-- The inferred kind of Box quantifies over the matchability.
useBox :: forall {m :: Matchability} (op :: Proxy (Bool %m -> Bool)). Box op -> Int
useBox (Box MkP) = 1
