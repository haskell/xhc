{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-non-total #-}

module TotalityBootCycleA where

import {-# SOURCE #-} TotalityBootCycleB (bootLoop)

callLoop :: Int -> Int
callLoop x = bootLoop x
