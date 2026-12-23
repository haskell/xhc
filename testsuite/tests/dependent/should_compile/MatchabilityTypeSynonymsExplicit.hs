{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE Modifiers #-}
{-# LANGUAGE NoDataKinds #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnsaturatedTypeFamilies #-}

module MatchabilityTypeSynonymsExplicit
  ( ExplicitM(..)
  , ExplicitU(..)
  , ExplicitCompatM(..)
  , ExplicitCompatU(..)
  , SameTagM
  , SameTagU
  ) where

import Data.Kind (Type)
import GHC.Matchability (Matchability, type Matchable, type Unmatchable, M, U)

type ExplicitM :: (Type %Matchable -> Type) -> Type
data ExplicitM f = MkExplicitM

type ExplicitU :: (Type %Unmatchable -> Type) -> Type
data ExplicitU f = MkExplicitU

type ExplicitCompatM :: (Type %M -> Type) -> Type
data ExplicitCompatM f = MkExplicitCompatM

type ExplicitCompatU :: (Type %U -> Type) -> Type
data ExplicitCompatU f = MkExplicitCompatU

type SameTagM :: Matchability
type SameTagM = Matchable

type SameTagU :: Matchability
type SameTagU = Unmatchable
