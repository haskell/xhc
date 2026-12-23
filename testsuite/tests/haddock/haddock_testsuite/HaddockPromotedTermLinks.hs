{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE TypeOperators #-}

module HaddockPromotedTermLinks
  ( myId
  , (.==)
  , idLaw
  , eqLaw
  ) where

import Data.Type.Equality ((:~:) (Refl))
import HaddockPromotedTermLinksPrim (myId (..), (.==) (..))

idLaw :: foreach (x :: Bool) -> myId x :~: x
idLaw _ = Refl

eqLaw :: foreach (b :: Bool) -> (b .== b) :~: True
eqLaw True  = Refl
eqLaw False = Refl
