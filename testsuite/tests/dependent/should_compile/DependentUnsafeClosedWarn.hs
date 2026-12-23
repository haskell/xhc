{-# LANGUAGE GHC2024, NoGeneralizedNewtypeDeriving, DependentTypes #-}
module DependentUnsafeClosedWarn where

import Data.Proxy (Proxy(..))

inc :: Int -> Int
inc x = x + 1

closed :: Proxy (inc 1)
closed = Proxy
