{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}

-- Check that SpecConstr on a joinrec matching a retained constructor beta-reduces
-- the resulting retained join rule without leaving a lambda around a join jump.
module SpecConstrRetainedJoinLint where

import Data.Type.Equality ((:~:) (Refl))
import Prelude (Maybe (..))

data Nat = Z | S Nat

decEqNat :: foreach (a :: Nat) -> foreach (b :: Nat) -> Maybe (a :~: b)
decEqNat Z Z = Just Refl
decEqNat (S a) (S b) = case decEqNat a b of
    Just Refl -> Just Refl
    Nothing -> Nothing
decEqNat _ _ = Nothing

data Tag (n :: Nat) where
    MkTag :: Tag n

data Entry where
    MkEntry :: foreach (n :: Nat) -> Tag n -> Entry

runLoop :: foreach (n :: Nat) -> foreach (dst :: Nat) -> Maybe (Tag dst)
runLoop n0 dst = loop (MkEntry n0 MkTag : []) []
  where
    loop :: [Entry] -> [Entry] -> Maybe (Tag dst)
    loop [] [] = Nothing
    loop [] back = loop back []
    loop (MkEntry n t : front) back =
        case decEqNat n dst of
            Just Refl -> Just t
            Nothing -> loop front (MkEntry (S n) MkTag : back)
