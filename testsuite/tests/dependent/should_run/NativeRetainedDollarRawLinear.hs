{-# LANGUAGE DependentTypes, LinearTypes, RankNTypes, TypeAbstractions #-}
module NativeRetainedDollarRawLinear where

import Data.Proxy (Proxy (..))
import NativeRetainedDollarLib

bad :: Bool %1 -> Retained P
bad count = MkRetained True $ \ @a _ _ _ -> case count of
  True -> Proxy
  False -> Proxy
