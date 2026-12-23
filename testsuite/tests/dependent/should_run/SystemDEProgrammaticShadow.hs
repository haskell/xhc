{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE LinearTypes #-}

module SystemDEProgrammaticShadow (shadowedL, shadowedP) where

import Data.Type.Equality ((:~:) (Refl))
import GHC.Exts (Multiplicity (One))
import GHC.Matchability (U)

type L = U
type P = One

shadowedL :: (Int %L -> Int) :~: (Int %U -> Int)
shadowedL = Refl

shadowedP :: (Int %P -> Int) :~: (Int %1 -> Int)
shadowedP = Refl
