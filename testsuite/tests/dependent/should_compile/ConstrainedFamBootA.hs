{-# LANGUAGE DependentTypes, ListTuplePuns, TypeFamilies, UndecidableInstances #-}
module ConstrainedFamBootA where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import ConstrainedFamBootUse

class Collects c where
  type Elem c :: Type

instance Collects [a] where
  type Elem [a] = a

type ElemTop :: Collects c => c -> Type
type family ElemTop c
type instance ElemTop [a] = a

type DelegateTop :: Collects c => c -> Type
type family DelegateTop c where
  DelegateTop c = Elem c

data Box c = Collects c => MkBox (Proxy (Elem c))

checkCycle :: Collects c => Proxy (DelegateTop c) -> Proxy c
checkCycle = useClosed
