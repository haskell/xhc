{-# LANGUAGE UnsaturatedTypeFamilies, Modifiers, DataKinds, PolyKinds #-}

-- A family callback of either matchability (GHC Proposal #242): the
-- argument decides the matchability variable of the family.
module NativeMatchabilityPolyFamily where

import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (Matchability (..))

type family Id a where
  Id a = a

type family Map (f :: a %(m :: Matchability) -> b) (xs :: [a]) :: [b] where
  Map _ '[]       = '[]
  Map f (x ': xs) = f x ': Map f xs

unmatchable :: Map Id '[Int, Bool] :~: '[Int, Bool]
unmatchable = Refl

matchable :: Map Maybe '[Int, Bool] :~: '[Maybe Int, Maybe Bool]
matchable = Refl
