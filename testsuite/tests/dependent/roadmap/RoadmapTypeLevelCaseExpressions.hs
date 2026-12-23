-- Roadmap card type-level-case-expressions: the card example `type F a = case a of True -> Int; False -> Bool`, and a case inside a type-level lambda.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns, TypeFamilies #-}
module RoadmapTypeLevelCaseExpressions where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.Matchability (U)

type F a = case a of
  True -> Int
  False -> Bool

p :: F True :~: Int
p = Refl

q :: F False :~: Bool
q = Refl

type Map :: (a %U -> b) -> List a -> List b
type family Map f xs where
  Map _ [] = []
  Map f (x : xs) = f x : Map f xs

r :: Map (\b -> case b of { True -> Int; False -> Char }) [True, False] :~: [Int, Char]
r = Refl
