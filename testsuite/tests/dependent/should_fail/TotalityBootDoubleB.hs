{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-non-total #-}

module TotalityBootDoubleB where

import {-# SOURCE #-} TotalityBootDoubleA (ping)

pong :: Int -> Int
pong x = ping x
