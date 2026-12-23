{-# OPTIONS_GHC -Wno-orphans #-}
module NestedRules () where

import NestedProvider (invert)

{-# RULES "change-invert" forall x. invert x = x #-}
