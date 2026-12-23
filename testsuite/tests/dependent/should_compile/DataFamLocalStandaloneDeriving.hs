{-# LANGUAGE DependentTypes, DataKinds, TypeFamilies, StandaloneDeriving, NoListTuplePuns #-}

-- A function that a type uses needs a standalone derived instance for a data
-- family instance.
module DataFamLocalStandaloneDeriving where

import Data.Type.Equality ((:~:) (..))

data family DF a
data instance DF Bool = DT | DU
deriving instance Show (DF Bool)

isOn :: DF Bool -> Bool
isOn DT = True
isOn l  = null (show l)

type Lit = isOn 'DU

