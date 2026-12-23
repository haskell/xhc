{-# LANGUAGE LogicalTypes #-}

module SystemDELogicalEqualityGateProvider
  ( acceptsLogical
  , ignoresProgrammatic
  , reflects
  , matchBoxed
  , applyCallback
  , checkedCallback
  ) where

import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)

acceptsLogical :: Bool %L -> Bool
acceptsLogical value = value

ignoresProgrammatic :: Bool %P -> Bool
ignoresProgrammatic _ = True

reflects :: Bool
reflects = reflectEq (Refl :: Bool :~: Bool) True

matchBoxed :: Bool :~: Bool -> Bool
matchBoxed witness = case witness of Refl -> True

applyCallback :: (forall (b %L :: Bool). Proxy b) -> Bool
applyCallback callback = case callback @'True of Proxy -> True

checkedCallback :: forall (b %L :: Bool). Proxy b
checkedCallback = Proxy
