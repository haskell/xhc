{-# LANGUAGE KindSignatures #-}

module SystemDEModeNamesProvider (Tagged (..), logical, programmatic, legacy) where

import GHC.Exts
import qualified GHC.TerminationMode as Mode

newtype Tagged (mode :: Mode.TerminationMode) = Tagged Int

logical :: Tagged Mode.L
logical = Tagged 1

programmatic :: Tagged Mode.P
programmatic = Tagged 2

data L = L deriving Show
data P = P deriving Show

legacy :: (L, P)
legacy = lazy (L, P)
