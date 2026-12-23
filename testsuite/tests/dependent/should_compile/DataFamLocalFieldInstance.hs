{-# LANGUAGE DependentTypes, DataKinds, TypeFamilies, NoListTuplePuns #-}

-- A function that a type uses needs a class instance for a datatype with a
-- field of a data family instance type.
module DataFamLocalFieldInstance where

data family DF a
data instance DF Bool = DT | DU

data T = MkT (DF Bool) | N

instance Show T where
  show N = "N"
  show (MkT _) = "MkT"

isN :: T -> Bool
isN N = True
isN t = null (show t)

type L = isN 'N
