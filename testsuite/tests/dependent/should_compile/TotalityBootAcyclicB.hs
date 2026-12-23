{-# LANGUAGE DependentTypes #-}

-- | Module B imports Box from A (closing the module cycle) without calling
-- back into A.useBoot or A.recBoot.
module TotalityBootAcyclicB where

import TotalityBootAcyclicA (Box (..))

{-# TOTAL bootInc #-}
bootInc :: Int -> Int
bootInc x = x + 1

{-# TOTAL wrapBox #-}
wrapBox :: Int -> Box
wrapBox x = Box (bootInc x)
