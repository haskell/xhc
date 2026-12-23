{-# LANGUAGE DependentTypes #-}
-- The export list hides the constructor Hidden.
module NativeLargeElimPartialExportProv (T (MkT), tf (..)) where

import Data.Kind (Type)

data T = MkT | Hidden

tf :: T -> Type
tf MkT = Int
tf Hidden = Bool
