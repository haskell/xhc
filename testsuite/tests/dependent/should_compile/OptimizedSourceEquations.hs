{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}

module OptimizedSourceEquations where

import Data.Type.Equality ((:~:) (Refl))
import OptimizedSourceEqProvider (singleton (..), tag (..))

proof :: foreach (f :: Bool) -> singleton (Just f) :~: [tag f]
proof _ = Refl
