{-# LANGUAGE DataKinds, DependentTypes, EmptyCase, GADTs, ListTuplePuns, Logical #-}

module LogicalIndexedDecisionProvider
  ( Dec (..), Member (..), Choice (..), choose, find, forceEmpty, forceInhabited
  , At (AtFalseA), coverageInput, cover, forceCoverage
  ) where

import Data.Type.Equality ((:~:) (Refl))
import LogicalIndexedDecisionData (Dec (..))

data Member (t :: Bool) (ts :: [Bool]) where
  Here :: forall {t :: Bool} {u :: Bool} {us :: [Bool]}.
    t :~: u -> Member t (u : us)
  There :: forall {t :: Bool} {u :: Bool} {us :: [Bool]}.
    Member t us -> Member t (u : us)

decide :: foreach (l %L :: Bool) (r %L :: Bool) -> Dec (l :~: r)
decide l r = case l of
  False -> case r of
    False -> Yes Refl
    True -> No (\eq -> case eq of {})
  True -> case r of
    False -> No (\eq -> case eq of {})
    True -> Yes Refl

find :: foreach (t %L :: Bool) (ts %L :: [Bool]) -> Dec (Member t ts)
find _ [] = No (\ix -> case ix of {})
find t (u : us) = case decide t u of
  Yes Refl -> Yes (Here Refl)
  No different -> case find t us of
    Yes present -> Yes (There present)
    No absent -> No (\ix -> case ix of
      Here eq -> different eq
      There later -> absent later)

data Choice (b :: Bool) (ts :: [Bool]) = Absent | Present Bool

{-# PROGRAMMATIC choose #-}
choose :: foreach (b %P :: Bool) (ts %L :: [Bool]) -> Choice b ts
choose _ [] = Absent
choose b (_ : _) = Present b

{-# PROGRAMMATIC forceEmpty #-}
forceEmpty :: Member True '[] %P -> Bool
forceEmpty x = case x of {}

{-# PROGRAMMATIC forceInhabited #-}
forceInhabited :: Bool %P -> Bool
forceInhabited x = case x of {}

data At (tag :: Bool) (b :: Bool) where
  AtFalseA :: At False b
  AtFalseB :: At False b
  AtTrue :: At True b

coverageInput :: foreach (b :: Bool) -> At False b
coverageInput b = case b of
  False -> AtFalseA
  True -> AtFalseB

cover :: foreach (b :: Bool) -> Choice b '[]
cover b = case coverageInput b of
  AtFalseA -> Present False
  AtFalseB -> Present True

{-# PROGRAMMATIC forceCoverage #-}
forceCoverage :: At False False %P -> Bool
forceCoverage x = case x of
  AtFalseA -> False
  AtFalseB -> True
