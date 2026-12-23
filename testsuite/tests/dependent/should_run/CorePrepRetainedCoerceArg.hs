{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}

module Main (main) where

import Data.Coerce (coerce)

data Nat = Z | S Nat

data Tag (n :: Nat) = MkTag Bool

data Keep (n :: Nat) (t :: Tag n) = MkKeep Bool

newtype BoxKeep (n :: Nat) (t :: Tag n) = MkBoxKeep (Keep n t)

unwrap ::
    foreach (n :: Nat) ->
    (foreach (y :: Tag n) -> BoxKeep n y) ->
    (foreach (y :: Tag n) -> Keep n y)
unwrap _ = coerce

{-# NOINLINE unwrapNoInline #-}
unwrapNoInline ::
    foreach (n :: Nat) ->
    (foreach (y :: Tag n) -> BoxKeep n y) ->
    (foreach (y :: Tag n) -> Keep n y)
unwrapNoInline _ = coerce

{-# NOINLINE readKeep #-}
readKeep ::
    foreach (n :: Nat) ->
    foreach (y :: Tag n) ->
    Keep n y ->
    Bool
readKeep _ _ (MkKeep b) = b

test1 :: Bool
test1 = case unwrap (S Z) (\_ -> MkBoxKeep (MkKeep True)) (MkTag False) of
    MkKeep b -> b

test2 :: Bool
test2 = case unwrapNoInline (S (S Z)) (\_ -> MkBoxKeep (MkKeep False)) (MkTag True) of
    MkKeep b -> b

test3 :: Bool
test3 = readKeep (S Z) (MkTag False) (MkKeep True)

main :: IO ()
main = do
    print test1
    print test2
    print test3
