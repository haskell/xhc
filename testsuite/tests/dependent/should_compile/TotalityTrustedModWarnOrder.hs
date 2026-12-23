{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-totality-pragmas -Wno-warnings-deprecations #-}

-- | Module-header TRUSTED composable in reverse order (TRUSTED before DEPRECATED).
module TotalityTrustedModWarnOrder
  {-# TRUSTED #-}
  {-# DEPRECATED "legacy trusted module" #-}
  where

import Unsafe.Coerce (unsafeCoerce)

revOrderTrust :: a -> a
revOrderTrust = unsafeCoerce
