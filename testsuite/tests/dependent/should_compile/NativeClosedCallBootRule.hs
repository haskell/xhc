{-# LANGUAGE DependentTypes #-}
-- The closed call reaches rules of containers, a GHC boot library.
-- GHC trusts those rules, so -O1 accepts the call.
module NativeClosedCallBootRule where

import qualified Data.Containers.ListUtils as L
import Data.Type.Equality ((:~:) (Refl))

unique :: L.nubOrd [3, 1, 3] :~: [3, 1]
unique = Refl
