{-# LANGUAGE DependentTypes, DataKinds, TypeFamilies, NoListTuplePuns #-}

-- A function that a type uses needs a local class instance for a data family
-- instance.
module DataFamLocalClassInstance where

data family DF a
data instance DF Bool = DT | DU

instance Show (DF Bool) where
  show DT = "DT"
  show DU = "DU"

isOn :: DF Bool -> Bool
isOn DT = True
isOn l  = null (show l)

type Lit = isOn 'DU
