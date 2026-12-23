{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-non-total #-}

module TotalityBootCycleB where

import TotalityBootCycleA (callLoop)

bootLoop :: Int -> Int
bootLoop x = callLoop x
