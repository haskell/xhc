{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
-- | A proof over Prelude map at -O1. The rules of base for map are trusted.
-- See Note [Source tables of imported functions] in GHC.Tc.Gen.ImportedTable.
module ImportedMapRulesProof where

import Data.Type.Equality ((:~:) (..))
import Data.List (List)

mapCons :: forall a b (f :: a -> b) (x :: a) (xs :: List a).
           map f (x : xs) :~: f x : map f xs
mapCons = Refl
