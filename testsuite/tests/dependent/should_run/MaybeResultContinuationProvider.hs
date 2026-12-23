{-# LANGUAGE DependentTypes #-}
module MaybeResultContinuationProvider (Depth (..), leaf (..), walk (..), leafLaw, emptyLaw) where

import Data.Type.Equality ((:~:) (Refl))

data Depth = Zero | Stop | Flip | More Depth

leaf :: Depth -> Bool -> Maybe Bool
leaf Zero b = Just b
leaf Stop _ = Nothing
leaf Flip _ = Just False
leaf (More n) b = walk n b

walk :: Depth -> Bool -> Maybe Bool
walk Zero b = Just b
walk Stop _ = Nothing
walk Flip b = Just b
walk (More n) b = case leaf n b of
    Nothing -> Nothing
    Just c -> walk n c

leafLaw :: foreach (b :: Bool) -> leaf Zero b :~: Just b
leafLaw _ = Refl

emptyLaw :: foreach (b :: Bool) -> walk Zero b :~: Just b
emptyLaw _ = Refl

localContinuationLaw :: foreach (b :: Bool) -> walk (More Zero) b :~: Just b
localContinuationLaw _ = Refl
