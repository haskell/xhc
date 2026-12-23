-- | Without -XDependentTypes, module-header TRUSTED is unrecognised.
module TotalityTrustedNoDependentTypesFail {-# TRUSTED #-} where

x :: Int
x = 1
