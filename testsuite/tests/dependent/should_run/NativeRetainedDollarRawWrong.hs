{-# LANGUAGE DataKinds, DependentTypes, RankNTypes, TypeAbstractions, TypeApplications #-}
module NativeRetainedDollarRawWrong where

import Data.Proxy (Proxy (..))
import NativeRetainedDollarLib

bad :: Retained P
bad = MkRetained True $ \ @a b _ _ -> (Proxy :: Proxy (P False))
