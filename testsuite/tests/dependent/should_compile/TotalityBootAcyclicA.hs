{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-non-total #-}

-- | Module A imports B.bootInc via SOURCE; there is no value-level cycle.
module TotalityBootAcyclicA where

import {-# SOURCE #-} TotalityBootAcyclicB (bootInc)

data Box = Box Int

data Nat = Zero | Succ Nat

useBoot :: Box -> Int
useBoot (Box n) = bootInc n

recBoot :: Nat -> Int
recBoot Zero     = bootInc 0
recBoot (Succ n) = recBoot n
