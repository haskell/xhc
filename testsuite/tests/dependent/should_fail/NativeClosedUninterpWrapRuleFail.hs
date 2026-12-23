{-# LANGUAGE DataKinds, DependentTypes, TypeOperators #-}
{-# OPTIONS_GHC -fenable-rewrite-rules -Wno-orphans -Wno-inline-rule-shadowing #-}
module NativeClosedUninterpWrapRuleFail where

import Data.Type.Equality ((:~:)(..))
import NativeClosedUninterpWrapRuleMid (Wrap, IdB, pub)
import NativeClosedUninterpWrapRuleProv (userFn)

{-# RULES "bad" userFn True = False #-}

usePub :: Wrap (IdB True) :~: True
usePub = pub
