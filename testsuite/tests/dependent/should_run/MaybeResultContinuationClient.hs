{-# LANGUAGE DependentTypes #-}
module MaybeResultContinuationClient where

import Data.Type.Equality ((:~:) (Refl))
import MaybeResultContinuationProvider (Depth (..), leaf (..), walk (..))

clientLeaf :: foreach (b :: Bool) -> leaf Zero b :~: Just b
clientLeaf _ = Refl

matchJust :: foreach (b :: Bool) -> walk (More Zero) b :~: Just b
matchJust _ = Refl

matchNothing :: foreach (b :: Bool) -> walk (More Stop) b :~: Nothing
matchNothing _ = Refl

retainedPayload :: walk (More Flip) True :~: Just False
retainedPayload = Refl
