{-# LANGUAGE DependentTypes #-}

-- | Downstream module C discharges A's pending boot dependencies cleanly to
-- VerdictTotal with zero warnings under -Werror=non-total -Werror=totality-pragmas.
module TotalityBootAcyclic where

import TotalityBootAcyclicA (Box (..), Nat (..), recBoot, useBoot)
import TotalityBootAcyclicB (wrapBox)

{-# TOTAL clientUseBoot #-}
clientUseBoot :: Box -> Int
clientUseBoot = useBoot

{-# TOTAL clientRecBoot #-}
clientRecBoot :: Nat -> Int
clientRecBoot = recBoot

{-# TOTAL clientRoundTrip #-}
clientRoundTrip :: Int -> Int
clientRoundTrip x = useBoot (wrapBox x)
