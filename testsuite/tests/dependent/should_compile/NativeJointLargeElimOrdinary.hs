{-# LANGUAGE DataKinds, NoDependentTypes, StandaloneKindSignatures, TypeFamilies #-}
module NativeJointLargeElimOrdinary where

import Data.Kind (Type)

type Outer :: Type
data Outer = MkOuter (OuterField 'False)

type Inner :: Type
data Inner = MkInner (InnerField 'True)

type family OuterField (b :: Bool) :: Type where
  OuterField 'False = ()
  OuterField 'True = Inner

type family InnerField (b :: Bool) :: Type where
  InnerField 'False = Outer
  InnerField 'True = ()

outer :: Outer
outer = MkOuter ()

inner :: Inner
inner = MkInner ()

data Nest a = Leaf a | Next (Nest [a])

depth :: Nest a -> Int
depth (Leaf _) = 0
depth (Next xs) = 1 + depth xs
