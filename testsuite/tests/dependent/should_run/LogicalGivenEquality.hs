{-# LANGUAGE DependentTypes, GADTs, LogicalTypes #-}

-- Equalities from a pattern match are evidence for a logical proof. A
-- constraint that the proof does not need makes no difference.
-- See Note [Matched equalities as logical evidence] in GHC.Core.Termination.
module Main (main) where

import Data.Type.Equality ((:~:) (Refl))
import LogicalGivenEqualityMatches
import LogicalGivenEqualityProvider (reuse)

matched :: foreach (a %L :: Bool) (q :: a :~: True) -> a :~: True
matched a q = case q of Refl -> reuse a Refl

flipped :: foreach (a %L :: Bool) (q :: True :~: a) -> a :~: True
flipped a q = case q of Refl -> reuse a Refl

unrelated :: foreach (a %L :: Bool) (q :: a :~: True) -> forall b. (b ~ Int) => b -> a :~: True
unrelated a q _ = case q of Refl -> reuse a Refl

closed :: forall b. (b ~ True) => b :~: True -> True :~: True
closed _ = reuse True Refl

-- The unfoldings of the imported functions contain the matches.
imported :: foreach (a %L :: Bool) (q :: IsTrue a) -> a :~: True
imported a q = small a q

main :: IO ()
main = case (matched True Refl, flipped True Refl, unrelated True Refl (3 :: Int), closed Refl) of
  (Refl, Refl, Refl, Refl) -> case (imported True IsTrue, chain True True Refl Refl, chained True True IsTrue Refl) of
    (Refl, Refl, Refl) -> do
      putStrLn "matched equalities"
      print (loop True (Payload 10 IsTrue) 5)
      print (both True False (Pair IsTrue IsFalse))
