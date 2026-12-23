{-# LANGUAGE DependentTypes, ListTuplePuns #-}
module NativeJointLargeElimProvider where

import Data.Kind (Type)

data Flag = Off | On

type Outer :: Type
data Outer = MkOuter (outerField Off)

type Inner :: Type
data Inner = MkInner (innerField On)

outerField :: Flag -> Type
outerField Off = type ()
outerField On = type Inner

innerField :: Flag -> Type
innerField Off = type Outer
innerField On = type ()

outer :: Outer
outer = MkOuter ()

inner :: Inner
inner = MkInner ()
