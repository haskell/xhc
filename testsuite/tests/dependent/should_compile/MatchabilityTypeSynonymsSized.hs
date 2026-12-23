{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE Modifiers #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE SizedTypes #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnsaturatedTypeFamilies #-}

module MatchabilityTypeSynonymsSized
  ( SizedFam(..)
  , ExplicitSizedFam(..)
  ) where

import Data.Kind (Type)
import GHC.Matchability
import GHC.Size (Size)

type SizedFam :: (Size %Unmatchable -> Type) -> Type
data SizedFam f = MkSizedFam

type ExplicitSizedFam :: (Size %Unmatchable -> Type) -> Type
data ExplicitSizedFam f = MkExplicitSizedFam
