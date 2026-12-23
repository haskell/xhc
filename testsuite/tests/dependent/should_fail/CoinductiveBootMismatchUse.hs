{-# LANGUAGE DependentTypes #-}
module CoinductiveBootMismatchUse where

import {-# SOURCE #-} CoinductiveBootMismatchFail (Stream)

idStream :: Stream a -> Stream a
idStream s = s
