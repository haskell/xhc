{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, DataKinds, PolyKinds #-}
module SizedExtKindFail where

import Data.Kind (Type)
import GHC.Size

-- Wall #1: Infty <# Infty is a kind error by construction.
badInftyLtInfty :: (Infty <# Infty) => ()
badInftyLtInfty = ()

-- Wall #1: Infty <# Fin i is a kind error by construction.
badInftyLtFin :: forall (i :: Size). (Infty <# Fin i) => ()
badInftyLtFin = ()

-- Wall #1: SizeUp Infty is a kind error by construction.
badUpInfty :: forall (f :: Size -> Type). f (SizeUp Infty) -> ()
badUpInfty _ = ()

-- Kind restriction on (<=#): only Size or ExtSize allowed (GHC-92856).
badLeKind :: (Int <=# Int) => ()
badLeKind = ()

-- Kind restriction on Delayed: only Size or ExtSize allowed (GHC-92856).
badDelayedKind :: Delayed Int (\j -> Int) -> Int
badDelayedKind _ = 0
