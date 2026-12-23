{-# LANGUAGE DependentTypes, RoleAnnotations, TypeFamilies #-}
module ConstrainedFamBootA where

import Data.Kind (Type)

class Collects c where
  type Elem c :: Type

type ElemTop :: Collects c => c -> Type
type family ElemTop c

type DelegateTop :: Collects c => c -> Type
type family DelegateTop c where ..

type role Box nominal
data Box c
