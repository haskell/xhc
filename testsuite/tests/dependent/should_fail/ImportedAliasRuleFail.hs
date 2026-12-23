{-# LANGUAGE DataKinds, DependentTypes #-}
module ImportedAliasRuleFail where

import Data.Type.Equality ((:~:)(Refl))
import ImportedAliasRuleFailProv (f)

-- f aliases g which has an active non-boot rewrite rule; f True must not prove True.
bad :: f True :~: True
bad = Refl
