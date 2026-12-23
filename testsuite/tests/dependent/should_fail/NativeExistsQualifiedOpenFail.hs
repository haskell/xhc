{-# LANGUAGE DependentTypes #-}
module NativeExistsQualifiedOpenFail where

import GHC.Exists

showAndReturn :: Show a => a -> (String, a)
showAndReturn x = (show x, x)

-- The unpacked existential witness must not escape its application scope.
badEscape :: (exists a. Show a /\ a) -> b
badEscape x = snd (showAndReturn x)

-- Opening Show a /\ a does not provide an Eq a dictionary.
badNoEq :: (exists a. Show a /\ a) -> Bool
badNoEq x = x == x

-- Opening a bare Show a /\ a does not provide an Eq a dictionary.
badBare :: (Show a /\ a) -> Bool
badBare p = p == p

-- A refutable pattern cannot expose the witness or supply an extra dictionary.
badLetEscape :: (exists a. Show a /\ Maybe a) -> b
badLetEscape p = let Just x = p in x

badLetEq :: (exists a. Show a /\ [a]) -> Bool
badLetEq p = let [x] = p in x == x
