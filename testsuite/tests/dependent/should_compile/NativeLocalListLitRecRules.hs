{-# LANGUAGE DependentTypes, GADTs, NoListTuplePuns #-}
module NativeLocalListLitRecRules where

import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)
import GHC.Matchability (U)

-- Self-recursive function with an unused higher-order argument and a list
-- literal (desugared via GHC.Internal.Base.build under -fenable-rewrite-rules).
insertGT :: (a -> a -> Ordering) -> a -> List a -> List a
insertGT _ x [] = [x]
insertGT cmp x (y : ys) = y : insertGT cmp x ys

consCase ::
    forall a.
    foreach (cmp :: a -> a -> Ordering) ->
    foreach (x :: a) -> foreach (y :: a) -> foreach (ys :: List a) ->
    insertGT cmp x (y : ys) :~: (y : insertGT cmp x ys)
consCase _ _ _ _ = Refl

-- Single-equation function using a list literal.
singleton :: a -> List a
singleton x = [x]

singletonCase :: forall a. foreach (x :: a) -> singleton x :~: (x : [])
singletonCase _ = Refl

-- Mutually recursive higher-order insertion using a list literal.
insertBy :: (a -> a -> Ordering) -> a -> List a -> List a
insertBy _ x [] = [x]
insertBy cmp x (y : ys) = insertAt (cmp x y) cmp x y ys

insertAt :: Ordering -> (a -> a -> Ordering) -> a -> a -> List a -> List a
insertAt GT cmp x y ys = y : insertBy cmp x ys
insertAt LT _ x y ys = x : y : ys
insertAt EQ _ x y ys = x : y : ys

data NotGT (o :: Ordering) where
    IsLT :: NotGT LT
    IsEQ :: NotGT EQ

data Sorted (cmp :: a %U -> a %U -> Ordering) (xs :: List a) where
    SNil  :: Sorted cmp []
    SOne  :: Sorted cmp [x]
    SCons :: NotGT (cmp x y) -> Sorted cmp (y : ys) -> Sorted cmp (x : y : ys)

insertBySorted ::
    forall a.
    foreach (cmp :: a -> a -> Ordering) ->
    (foreach (u :: a) -> foreach (v :: a) -> cmp u v :~: GT -> cmp v u :~: LT) ->
    foreach (x :: a) ->
    foreach (xs :: List a) ->
    Sorted cmp xs ->
    Sorted cmp (insertBy cmp x xs)
insertBySorted cmp flipGT x xs s = case xs of
    [] -> case s of SNil -> SOne
    y : ys -> case cmp x y of
        LT -> SCons IsLT s
        EQ -> SCons IsEQ s
        GT -> case flipGT x y Refl of
            Refl -> case ys of
                [] -> SCons IsLT SOne
                z : _ -> case s of
                    SCons yz rest -> case cmp x z of
                        GT -> SCons yz (insertBySorted cmp flipGT x ys rest)
                        LT -> SCons IsLT (insertBySorted cmp flipGT x ys rest)
                        EQ -> SCons IsLT (insertBySorted cmp flipGT x ys rest)
