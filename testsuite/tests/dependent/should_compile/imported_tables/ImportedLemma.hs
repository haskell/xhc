{-# LANGUAGE DependentTypes #-}
-- | The interface of this module refers to the table of (&&), which the
-- interface of its defining module does not declare.
module ImportedLemma (andTrue) where

import Data.Type.Equality ((:~:) (..))

andTrue :: forall (b :: Bool). (True && b) :~: b
andTrue = Refl
