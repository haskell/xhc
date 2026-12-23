{-# LANGUAGE DependentTypes, TypeFamilies #-}
module ExistsStuckFamilyPayload where

import Data.Kind (Type)
import GHC.Exists (data Pack)

data Nat = Z | S Nat

type family H (n :: Nat) :: Nat

data Flag (n :: Nat) = MkFlag

type HiddenH = exists (b :: Nat) | Flag (H b)

hh :: HiddenH
hh = undefined

hhId :: HiddenH -> HiddenH
hhId x = id x

packConcrete :: Flag (H Z) -> HiddenH
packConcrete f = Pack @Z f
