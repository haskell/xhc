{-# LANGUAGE DataKinds, DependentTypes, RankNTypes, TypeAbstractions #-}
module NativeRetainedDollarWrong where

import Data.Proxy (Proxy (..))
import NativeRetainedDollarLib

bad :: Retained P
bad = construct $ \ @a b _ _ -> (Proxy :: Proxy (P False))
