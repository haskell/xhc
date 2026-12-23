{-# LANGUAGE DependentTypes, GADTs #-}
module ParcelLocal (Shape (..), Stamp (..), Parcel, parcelWitness (..), payloadLocal) where

import Data.Kind (Type)
import GHC.Sigma (Sigma (Pair))

data Shape = Round | Square

data Stamp :: Shape -> Type where
    RoundStamp :: Stamp Round
    SquareStamp :: Stamp Square

type Parcel = some (shape :: Shape) | Stamp shape

parcelWitness :: Parcel -> Shape
parcelWitness (Pair shape _) = shape

payloadLocal :: foreach (parcel :: Parcel) -> Stamp (parcelWitness parcel)
payloadLocal (Pair _ stamp) = stamp
