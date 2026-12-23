{-# LANGUAGE DependentTypes #-}
module NativeJointLargeElimKindCycle where

import Data.Kind (Type)

type Outer :: outerKind False
data Outer = MkOuter

type Inner :: Type
data Inner = MkInner (innerField True)

outerKind :: Bool -> Type
outerKind False = type Type
outerKind True = type Inner

innerField :: Bool -> Type
innerField False = type Outer
innerField True = type ()
