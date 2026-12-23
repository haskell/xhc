{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}

module GadtListLitBuildRuleClientFail (ok0) where

import Data.Type.Equality ((:~:) (Refl))
import GHC.Exts (build)
import GadtListLitO1CertLateLib (G (..), T (..), toTm (..))

{-# RULES "evil/build" forall g. build g = [] #-}

ok0 :: toTm G0 :~: TC []
ok0 = Refl
