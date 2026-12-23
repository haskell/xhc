{-# LANGUAGE DependentTypes #-}

-- A large elimination whose last row is a catch-all. The first matching
-- row wins.
module NativeLargeElimCatchAll where

import Data.Kind (Type)

data T = MkT | Other | Third

g :: T -> Type
g MkT = Int
g _   = Bool

h :: T -> Type
h MkT = Int
h t   = g t

first :: g MkT
first = 5

other :: g Other
other = True

viaVariable :: h Third
viaVariable = False
