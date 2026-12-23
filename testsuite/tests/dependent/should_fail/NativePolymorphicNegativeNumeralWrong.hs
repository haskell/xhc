{-# LANGUAGE DependentTypes, NegativeLiterals #-}
module NativePolymorphicNegativeNumeralWrong where

import Data.Proxy (Proxy)
import NativePolymorphicNegativeNumeralProvider (negative)

wrong :: Proxy (-4 :: Int)
wrong = negative @Int
