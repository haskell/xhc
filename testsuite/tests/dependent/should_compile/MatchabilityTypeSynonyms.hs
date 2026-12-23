{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE Modifiers #-}
{-# LANGUAGE NoDataKinds #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnsaturatedTypeFamilies #-}

module MatchabilityTypeSynonyms
  ( UnqualM(..)
  , UnqualU(..)
  , CompatM(..)
  , CompatU(..)
  , ViaExtsM(..)
  , ViaExtsU(..)
  , ViaTypesM(..)
  , ViaTypesU(..)
  , choose
  , inspect
  , checkCompat
  ) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import qualified GHC.Exts as GE
import GHC.Matchability
import qualified GHC.Types as GT
import MatchabilityTypeSynonymsExplicit (SameTagM, SameTagU)
import MatchabilityTypeSynonymsSized ()

type UnqualM :: (Type %Matchable -> Type) -> Type
data UnqualM f = MkUnqualM

type UnqualU :: (Type %Unmatchable -> Type) -> Type
data UnqualU f = MkUnqualU

type CompatM :: (Type %M -> Type) -> Type
data CompatM f = MkCompatM

type CompatU :: (Type %U -> Type) -> Type
data CompatU f = MkCompatU

type ViaExtsM :: (Type %GE.Matchable -> Type) -> Type
data ViaExtsM f = MkViaExtsM

type ViaExtsU :: (Type %GE.Unmatchable -> Type) -> Type
data ViaExtsU f = MkViaExtsU

type ViaTypesM :: (Type %GT.Matchable -> Type) -> Type
data ViaTypesM f = MkViaTypesM

type ViaTypesU :: (Type %GT.Unmatchable -> Type) -> Type
data ViaTypesU f = MkViaTypesU

-- Term-level Matchability constructors remain available alongside the type synonyms.
choose :: Bool -> Matchability
choose True  = Matchable
choose False = Unmatchable

inspect :: Matchability -> Bool
inspect Matchable   = True
inspect Unmatchable = False

-- Type synonyms match M, U, and the re-exports from GHC.Exts and GHC.Types.
checkCompat
  :: ( Matchable :~: M
     , Unmatchable :~: U
     , Matchable :~: GE.Matchable
     , Unmatchable :~: GT.Unmatchable
     , SameTagM :~: Matchable
     , SameTagU :~: Unmatchable
     )
checkCompat = (Refl, Refl, Refl, Refl, Refl, Refl)
