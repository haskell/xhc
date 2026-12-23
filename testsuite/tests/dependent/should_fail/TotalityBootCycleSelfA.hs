{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-non-total #-}

module TotalityBootCycleSelfA where

import {-# SOURCE #-} TotalityBootCycleSelfFail (bootLoop)

callLoop :: Int -> Int
callLoop x = bootLoop x
