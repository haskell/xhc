{-# LANGUAGE DependentTypes, Logical #-}

module LogicalVectorProof (atMostEqual, projectPredecessor) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (funext, funextAt)
import PackedVecLibrary (Nat(..), previous (..))

-- | Classify a checked ordering.
atMostEqual :: Ordering %L -> Bool
atMostEqual ordering = case ordering of
    LT -> True
    EQ -> True
    GT -> False

-- | Project the proof that a successor's predecessor is its original length.
projectPredecessor :: %L foreach (n %L :: Nat) -> previous (S n) :~: n
projectPredecessor n =
    funext @(\m -> previous (S m)) @(\m -> m)
        (\_ -> Refl)
        (\w -> funextAt w n)
