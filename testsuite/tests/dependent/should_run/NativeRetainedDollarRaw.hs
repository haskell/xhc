{-# LANGUAGE DataKinds, DependentTypes, RankNTypes, TypeAbstractions, TypeApplications #-}
module NativeRetainedDollarRaw where

import Data.Proxy (Proxy (..))
import NativeRetainedDollarLib

raw :: Retained P
raw = MkRetained @P True $ \ @a _ _ _ -> Proxy
