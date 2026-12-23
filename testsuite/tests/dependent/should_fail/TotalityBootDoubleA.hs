{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-non-total #-}

module TotalityBootDoubleA where

import {-# SOURCE #-} TotalityBootDoubleB (pong)

ping :: Int -> Int
ping x = pong x
