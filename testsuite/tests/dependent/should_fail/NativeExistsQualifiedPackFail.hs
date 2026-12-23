{-# LANGUAGE DependentTypes #-}
module NativeExistsQualifiedPackFail where

import GHC.Exists

-- Checking against C /\ ty needs C (draft proposal #473, rule GenQualified).
bad :: forall a. a -> (Show a /\ a)
bad x = x
