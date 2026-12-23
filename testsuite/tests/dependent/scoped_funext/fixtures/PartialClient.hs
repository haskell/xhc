{-# LANGUAGE GADTs #-}
module PartialClient where

import Data.Type.Equality ((:~:)(Refl))
import Provider (project)

bad :: Bool
bad = case project undefined of Refl -> True
