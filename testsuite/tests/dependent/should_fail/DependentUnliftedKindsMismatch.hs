{-# LANGUAGE DependentTypes, MagicHash, NoListTuplePuns, TypeFamilies #-}
module DependentUnliftedKindsMismatch where

import Data.Type.Equality ((:~:) (Refl))
import GHC.Exts (Int#)

type family IsZero (x :: Int#) :: Bool where
  IsZero 0# = True
  IsZero _ = False

badKindWord = Refl :: IsZero 0## :~: True

badKindChar = Refl :: IsZero 'a'# :~: True

badValue = Refl :: IsZero 1# :~: True
