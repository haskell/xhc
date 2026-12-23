{-# LANGUAGE DataKinds, DependentTypes, TypeFamilies, NoListTuplePuns #-}

-- Large eliminations over data family instances. DataFamLargeElimFail
-- checks that their calls stay stuck where the term calls do not reduce.
module DataFamLargeElimFailLib where

import Data.Kind (Type)

data family DF a

data instance DF Bool = DT | DU Bool

g :: DF Bool -> Type
g DT = Int
g (DU True) = Bool
g (DU False) = Char

-- No row matches DU.
gm :: DF Bool -> Type
gm DT = Int

-- An instance with a strict field.
data family DS a

data instance DS Bool = DSN | DSJ !Bool

gs :: DS Bool -> Type
gs DSN = Int
gs _ = Bool

-- The function does not match the parameter of the instance type.
k :: DF Bool -> Bool -> Type
k _ True = Int
k _ False = Bool
