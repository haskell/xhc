{-# LANGUAGE DependentTypes #-}
module OpenRegisteredNumeralOutOfBounds where

import Data.Type.Equality ((:~:)(Refl))
import OpenRegisteredNumerals (Bound(Succ, Zero), Fin(FZ))

forced :: (1 :: Fin ('Succ 'Zero)) :~: 'FZ
forced = Refl
