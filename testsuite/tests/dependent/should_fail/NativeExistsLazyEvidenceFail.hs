{-# LANGUAGE DependentTypes #-}
module NativeExistsLazyEvidenceFail where

import Data.Coerce (Coercible)
import GHC.Exists

wrongRole :: (exists a. Coercible a Bool /\ Maybe a) -> Bool
wrongRole p = let Just x = p in x

data Stored where
  Stored :: Show a => a -> Stored

badLocalEvidence :: (exists b. Maybe (Stored, b)) -> Bool
badLocalEvidence p = let Just (Stored x, _) = p in const True x

conflate :: (exists a. Eq a /\ Maybe a) -> (exists b. Eq b /\ Maybe b) -> Bool
conflate p q = let Just x = p in let Just y = q in x == y
