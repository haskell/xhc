-- Roadmap card type-level-lambdas: the card example Map (\f -> f Int) [Maybe, Either String, IO], with an unmatchable, a matchability-polymorphic and an unannotated Map.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns, TypeFamilies #-}
module RoadmapTypeLevelLambdas where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.Matchability (Matchability, U)

type MapU :: (a %U -> b) -> List a -> List b
type family MapU f xs where
  MapU _ [] = []
  MapU f (x : xs) = f x : MapU f xs

type MapM :: forall (m :: Matchability) a b. (a %m -> b) -> List a -> List b
type family MapM f xs where
  MapM _ [] = []
  MapM f (x : xs) = f x : MapM f xs

-- Without a kind signature, Proposal #242 generalises the matchability.
type family MapG f xs where
  MapG _ [] = []
  MapG f (x : xs) = f x : MapG f xs

p1 :: MapU (\f -> f Int) [Maybe, Either String, IO] :~: [Maybe Int, Either String Int, IO Int]
p1 = Refl

p2 :: MapM (\f -> f Int) [Maybe, Either String, IO] :~: [Maybe Int, Either String Int, IO Int]
p2 = Refl

p3 :: MapG (\f -> f Int) [Maybe, Either String, IO] :~: [Maybe Int, Either String Int, IO Int]
p3 = Refl

p4 :: MapM Maybe [Int] :~: [Maybe Int]
p4 = Refl
