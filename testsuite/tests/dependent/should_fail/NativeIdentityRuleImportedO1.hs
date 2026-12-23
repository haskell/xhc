{-# LANGUAGE DependentTypes #-}

-- A rewrite rule for an imported identity function, declared in its
-- provider module, keeps the checked equation unavailable when rewrite rules
-- are on.
module NativeIdentityRuleImportedO1 where

import NativeIdentityRuleO1Prov (Fin (..), One, polyId)

imported :: Fin (polyId One)
imported = FZ
