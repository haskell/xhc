{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}

-- Check that LiberateCase does not duplicate a loop body that binds retained
-- constructor fields without cloning them.
module LiberateCaseRetainedBinderLint where

import Prelude (Bool (..), Maybe (..))

data Nat = Z | S Nat

data Tag (n :: Nat) where
    MkTag :: Tag n

data Entry where
    MkEntry :: foreach (n :: Nat) -> Tag n -> Entry

runLoop :: foreach (n :: Nat) -> Bool -> Maybe Bool
runLoop n0 flag = loop (MkEntry n0 MkTag : []) []
  where
    loop :: [Entry] -> [Entry] -> Maybe Bool
    loop [] [] = Nothing
    loop [] back = loop back []
    loop (MkEntry n t : front) back =
        case flag of
            True -> Just True
            False -> loop front (MkEntry n t : back)
