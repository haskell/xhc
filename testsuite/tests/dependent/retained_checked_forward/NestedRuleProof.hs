{-# LANGUAGE DependentTypes #-}
module NestedRuleProof where

import NestedCaller (computed (..))
import Data.Type.Equality ((:~:) (Refl))
import NestedProvider (Ix (Token), produce (..), seed (..))

agree :: foreach (b :: Bool) -> foreach (mark :: Bool)
      -> computed b (Token False mark) :~: produce @b (seed @b (Token True mark))
agree _ _ = Refl
