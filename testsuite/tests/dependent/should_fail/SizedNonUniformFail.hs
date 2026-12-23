{-# LANGUAGE DependentTypes, SizedTypes, GADTs, ScopedTypeVariables, TypeApplications #-}
module SizedNonUniformFail where

import Data.Proxy (Proxy(..))
import Data.Typeable (Typeable, typeRep)
import GHC.Size

-- Size parameters must remain uniform in GADT constructor return types.
data BadGadt (i :: Size) where
  BadZero :: BadGadt Size0

-- Size has no Typeable runtime representation.
badTypeable :: Typeable Size => Proxy Size -> String
badTypeable p = show (typeRep p)

useBadTypeable :: String
useBadTypeable = badTypeable (Proxy @Size)
