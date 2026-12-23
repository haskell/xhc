{-# LANGUAGE GADTs #-}
module SizedDisabledFail where

import GHC.Size

-- Declaring a sized datatype requires -XSizedTypes.
data BadNoExt (i :: Size) = MkBadNoExt
