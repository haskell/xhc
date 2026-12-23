{-# LANGUAGE DependentTypes, ListTuplePuns #-}
module NativeJointLargeElimProviderReordered where

import Data.Kind (Type)

data Flag = Off | On

innerField :: Flag -> Type
innerField Off = type Outer
innerField On = type ()

outerField :: Flag -> Type
outerField Off = type ()
outerField On = type Inner

type Inner :: Type
data Inner = MkInner (innerField On)

type Outer :: Type
data Outer = MkOuter (outerField Off)

outer :: Outer
outer = MkOuter ()

inner :: Inner
inner = MkInner ()
