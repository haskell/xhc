{-# LANGUAGE Logical #-}
module ProgrammaticClient (checked) where

import Data.Type.Equality ((:~:)(Refl))
import Indexed (Nat(..))
import Provider (project)

checked :: %P Bool
checked = case project (S Z) of Refl -> True
