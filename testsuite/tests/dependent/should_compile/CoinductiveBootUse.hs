{-# LANGUAGE DependentTypes #-}
module CoinductiveBootUse where

import {-# SOURCE #-} CoinductiveBoot (Stream)

idStream :: Stream a -> Stream a
idStream s = s
