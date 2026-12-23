{-# LANGUAGE DependentTypes #-}
module NativeOpaqueIntFieldProvider (T (..), D (..), useP) where

import Data.Proxy (Proxy)

-- A closed lifted data type is an opaque retained field domain.
data T where
  MkT :: foreach (b :: Int) -> Proxy b -> T

data D where
  MkD :: foreach (d :: Double) -> foreach (i :: Integer) -> Proxy d -> D

useP :: foreach (n :: Int) -> Proxy n -> Int
useP n _ = n + 1
