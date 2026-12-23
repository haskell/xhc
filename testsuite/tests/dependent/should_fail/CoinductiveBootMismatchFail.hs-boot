{-# LANGUAGE DependentTypes #-}
module CoinductiveBootMismatchFail where

import Data.Kind (Type)

data Stream (a :: Type)
