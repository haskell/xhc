{-# LANGUAGE DependentTypes #-}
-- The tables of RetainedConResultLib reduce in another module.
module RetainedConResult where

import Data.Type.Equality ((:~:) (Refl))
import RetainedConResultLib

mkRTrue :: mkR True :~: MkR Z True
mkRTrue = Refl

mkDTrue :: mkD True :~: MkD Z VNil
mkDTrue = Refl

mkDFalse :: mkD False :~: MkD (S Z) (VCons True VNil)
mkDFalse = Refl

leafRUFalse :: leafRU False :~: RULeaf
leafRUFalse = Refl

mkRUTrue :: mkRU True :~: RULeaf
mkRUTrue = Refl

mkRUFalse :: mkRU False :~: RUNode Z RULeaf
mkRUFalse = Refl
