{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies #-}
module OpenRegisteredNumeralUnmatched where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TypeNats.Experimental (FromNatural)

data OnlyOff (b :: Bool) = OnlyOff

type instance FromNatural (OnlyOff 'False) 0 = 'OnlyOff

closed :: (0 :: OnlyOff 'False) :~: 'OnlyOff
closed = Refl

open :: forall (b :: Bool). (0 :: OnlyOff b) :~: 'OnlyOff
open = Refl
