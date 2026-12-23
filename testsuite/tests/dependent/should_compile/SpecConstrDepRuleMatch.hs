{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NoListTuplePuns #-}

-- Regression test for dependent RULE matching under SpecConstr at -O2.
-- Inside an unrefined case branch (case es of [] -> ...), es unfolds to []
-- without a nominal coercion. A SpecConstr rule specialised on [] must not
-- rewrite (fieldTarget @sub es) to ($sfieldTarget @sub), because the call
-- prefix has type (Field es sub -> Is sub) whereas the specialised worker has
-- type (Field '[] sub -> Is sub).
module SpecConstrDepRuleMatch (
    Is (..),
    Field (..),
    fieldTarget,
    useEmpty,
    useCons,
) where

import GHC.List (List (..))

data Is a where
    Is :: foreach (x :: a) -> Is x

data Field (es :: List Bool) (sub :: Bool) where
    Selected :: Field (x : xs) x
    After :: Field xs sub -> Field (x : xs) sub
    Skip :: Field es sub -> Field es sub

fieldTarget :: foreach (es :: List Bool) -> Field es sub -> Is sub
fieldTarget (x : _) Selected = Is x
fieldTarget (_ : xs) (After rest) = fieldTarget xs rest
fieldTarget es (Skip rest) = fieldTarget es rest

useEmpty :: Field [] sub -> Is sub
useEmpty fld = fieldTarget [] fld

useCons :: Field [True, False] sub -> Is sub
useCons fld = fieldTarget [True, False] fld
