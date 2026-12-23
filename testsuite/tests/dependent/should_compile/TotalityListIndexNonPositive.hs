{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Check that a strictly positive GADT indexed by a first-order datatype
-- containing a List does not trigger a non-positive datatype warning.
module TotalityListIndexNonPositive where

import Data.Kind (Type)
import GHC.List (List)

data N = Z | S N

data Tree = Leaf | Node (List Tree)

data Rel :: Tree -> Tree -> Type where
    RRefl :: Rel a a
    RNode :: Rel a b -> Rel (Node (a : [])) (Node (b : []))

data Star :: Tree -> Tree -> Type where
    SNil :: Star a a
    SCons :: Rel a b -> Star b c -> Star a c

starLen :: Star a b -> N
starLen SNil = Z
starLen (SCons _ rest) = S (starLen rest)
