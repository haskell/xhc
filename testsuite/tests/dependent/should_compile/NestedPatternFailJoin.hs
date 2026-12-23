{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}

-- Check that a total function with a nested constructor pattern inside a list
-- still receives a checked source table when desugared with a fail join point.
module NestedPatternFailJoin where

import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)

data N = Z | S N

data D = D1 Bool | D2

lookupDecl :: List D -> N -> Bool
lookupDecl [] _ = False
lookupDecl (D1 b : _) Z = b
lookupDecl (D2 : _) Z = False
lookupDecl (_ : ds) (S n) = lookupDecl ds n

useRet :: foreach (ds :: List D) (n :: N) (r :: Bool) -> r :~: lookupDecl ds n -> Bool
useRet _ _ r _ = r

callUse :: foreach (ds :: List D) (n :: N) -> Bool
callUse ds n = useRet ds n (lookupDecl ds n) Refl
