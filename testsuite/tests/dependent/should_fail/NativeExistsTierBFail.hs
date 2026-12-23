{-# LANGUAGE DependentTypes #-}
module NativeExistsTierBFail where

import GHC.Exists
import GHC.Tuple (Tuple2)

showAndReturn :: Show a => a -> Tuple2 String a
showAndReturn x = (show x, x)

-- Ambiguous forall variable a does not occur in exists b. Show b /\ b.
badAmbig :: exists b. Show b /\ b
badAmbig =
  let ambig :: forall a. Show a => exists b. Show b /\ b
      ambig = (1 :: Int)
  in ambig

-- Existential witness unpacked in a let RHS must not escape through the body.
badLetEscape :: (exists a. Show a /\ a) -> b
badLetEscape p = let r = showAndReturn p in snd r

-- Existential witness must not escape through a tuple result.
badTupleEscape :: (exists a. Show a /\ a) -> Tuple2 String b
badTupleEscape p = showAndReturn p

-- Opening Show a /\ Bool in an if condition does not provide Eq a.
badIfNoEq :: (Show a /\ Bool) -> a -> Bool
badIfNoEq p x = if p then x == x else False
