{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-inline-rule-shadowing #-}
module LocalOrdDefaultRule where

import Data.Type.Equality ((:~:)(Refl))

data Colour = Red | Green | Blue deriving (Eq, Ord)

{-# RULES "change/max" forall (x :: Colour) (y :: Colour). max x y = Red #-}

largest :: max Green Red :~: Green
largest = Refl
