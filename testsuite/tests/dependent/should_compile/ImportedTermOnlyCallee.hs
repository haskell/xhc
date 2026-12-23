{-# LANGUAGE DataKinds, DependentTypes, ListTuplePuns #-}

-- Check that a provider function calling an imported non-dependent callee
-- still publishes checked source equations for clients.
module ImportedTermOnlyCallee where

import Data.Type.Equality ((:~:) (Refl))
import ImportedTermOnlyCalleeProv (rev (..))

revNil :: forall a. rev ('[] :: [a]) :~: '[]
revNil = Refl

revSing :: forall a (x :: a). rev '[x] :~: '[x]
revSing = Refl
