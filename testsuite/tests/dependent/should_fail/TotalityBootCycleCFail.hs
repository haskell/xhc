{-# LANGUAGE DependentTypes #-}

-- | Downstream module C must reject a mutual recursion cycle across hs-boot.
module TotalityBootCycleCFail where

import TotalityBootCycleA (callLoop)
import TotalityBootCycleB (bootLoop)

{-# TOTAL clientCallLoop #-}
clientCallLoop :: Int -> Int
clientCallLoop x = callLoop x

{-# TOTAL clientBootLoop #-}
clientBootLoop :: Int -> Int
clientBootLoop x = bootLoop x
