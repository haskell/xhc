{-# LANGUAGE DependentTypes #-}

-- | Module B closing an hs-boot cycle with mutual recursion must reject TOTAL.
module TotalityBootCycleSelfFail where

import TotalityBootCycleSelfA (callLoop)

{-# TOTAL bootLoop #-}
bootLoop :: Int -> Int
bootLoop x = callLoop x
