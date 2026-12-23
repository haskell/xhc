{-# LANGUAGE GHC2024, NoGeneralizedNewtypeDeriving, DependentTypes, Safe #-}
module DependentSafeLocalClosedFail where

import Data.Proxy (Proxy(..))

inc :: Int -> Int
inc x = x + 1

closedBad :: Proxy (inc 1)
closedBad = Proxy
