{-# LANGUAGE DependentTypes #-}

-- | A module carrying a module-header TRUSTED pragma must trigger
-- -Wtrusted-pragmas (in -Wtotality-pragmas) even when it has zero bindings.
module TotalityTrustedModEmptyFail {-# TRUSTED #-} where
