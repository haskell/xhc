{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DependentTypes #-}

module Claim (claim) where

import Data.Type.Equality ((:~:) (Refl))
import Provider (observe (..))

claim :: forall (b :: Bool). observe True b :~: True
claim = Refl
