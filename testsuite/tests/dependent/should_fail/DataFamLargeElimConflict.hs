{-# LANGUAGE DataKinds, DependentTypes, TypeFamilies, NoListTuplePuns #-}

-- Two instances of a data family conflict. GHC reports the conflict once,
-- also when a large elimination over the family is checked early.
module DataFamLargeElimConflict where

import Data.Kind (Type)

data family DF a

data instance DF Bool = DT

data instance DF Bool = DU

g :: DF Bool -> Type
g DT = Int
