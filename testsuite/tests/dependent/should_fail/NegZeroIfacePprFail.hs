{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NegativeLiterals #-}
-- Regression test: Iface.Type must parenthesize -0.0 Double and Float type
-- literals inside type applications using isNegativeZero.
module NegZeroIfacePprFail where

import Data.Proxy (Proxy (..))

badDouble :: Proxy (-0.0 :: Double)
badDouble = Proxy :: Proxy (0.0 :: Double)

badFloat :: Proxy (-0.0 :: Float)
badFloat = Proxy :: Proxy (0.0 :: Float)
