{-# LANGUAGE DependentTypes, Logical #-}
module LogicalProofBreakpoint where

import Data.Type.Equality ((:~:)(Refl))

keep :: %L foreach (b %L :: Bool) -> (b :~: b) %L -> b :~: b
keep _ eq = eq

keepBool :: Bool %L -> Bool
keepBool b = b

answer :: %P Bool
answer = case keep True Refl of
  Refl -> keepBool True
