{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE LinearTypes #-}
-- Client importing a signature whose shadowed multiplicity variable appears
-- on a DepFunTy binder (tests tidyVarBndr tidying idMult).
module TidyDepFunMult (useShadowed) where

import GHC.Types (Multiplicity (..))
import TidyDepFunMultProv

useShadowed :: (Int, MBox 'One Nat)
useShadowed = shadowedMult @'Many (\x -> x) (1 :: Int) @'One Z Proxy
