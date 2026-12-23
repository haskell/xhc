{-# LANGUAGE DependentTypes, Logical #-}
module RawEstablish where

import Data.Type.Equality ((:~:))
import GHC.TerminationMode (funext)
import Indexed (IdN, PlusZ, plusZero)

raw :: %L PlusZ :~: IdN
raw = funext plusZero
