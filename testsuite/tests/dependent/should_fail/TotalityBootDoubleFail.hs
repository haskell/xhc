{-# LANGUAGE DependentTypes #-}

-- | Downstream module C must reject a double-SOURCE mutual recursion cycle.
module TotalityBootDoubleFail where

import TotalityBootDoubleA (ping)
import TotalityBootDoubleB (pong)

{-# TOTAL clientPing #-}
clientPing :: Int -> Int
clientPing x = ping x

{-# TOTAL clientPong #-}
clientPong :: Int -> Int
clientPong x = pong x
