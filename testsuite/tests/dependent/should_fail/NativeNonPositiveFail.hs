{-# LANGUAGE DependentTypes #-}

module NativeNonPositiveFail where

import Data.Void (Void)

-- Curry's paradox must be rejected under -Werror=non-positive-datatypes.
data Bad = MkBad (Bad -> Void)

{-# NOINLINE selfApp #-}
selfApp :: Bad -> Void
selfApp b = case b of MkBad f -> f b

boom :: Void
boom = selfApp (MkBad selfApp)
