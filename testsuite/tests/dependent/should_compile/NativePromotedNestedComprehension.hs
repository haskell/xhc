{-# LANGUAGE DependentTypes, NoListTuplePuns, UndecidableInstances #-}
module NativePromotedNestedComprehension where

import Data.Type.Equality ((:~:)(Refl))
import GHC.List (List)

type Select (rows :: List (List Bool)) = [b | row <- rows, b <- row, b]

nested :: Select [[False,True], [False]] :~: [True]
nested = Refl
