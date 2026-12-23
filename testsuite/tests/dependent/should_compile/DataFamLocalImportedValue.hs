{-# LANGUAGE DependentTypes, DataKinds, TypeFamilies, NoListTuplePuns #-}

-- A function that a type uses reaches a data family instance only through an
-- imported value, and needs the derived instance of the local data instance.
module DataFamLocalImportedValue where

import DataFamLocalImportedValueLib
import Data.Type.Equality ((:~:) (..))

data instance DF Bool = DT | DU deriving Show

data Colour = Red | Green

isRed :: Colour -> Bool
isRed Red = True
isRed c   = null (show lib)

type Answer = isRed 'Green

redIsRed :: isRed 'Red :~: 'True
redIsRed = Refl
