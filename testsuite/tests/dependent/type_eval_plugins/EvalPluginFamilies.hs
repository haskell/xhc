{-# LANGUAGE DataKinds, TypeFamilies #-}
module EvalPluginFamilies where

import Data.Kind (Type)

-- The external operation is the identity on Bool. This declaration leaves
-- it abstract so the evaluator needs the plugin's evidence for that rule.
type family ExternalIdentity (b :: Bool) :: Bool where

-- An ordinary closed equation. This must reduce with or without a plugin.
type family NativeIdentity (b :: Bool) :: Bool where
  NativeIdentity b = b

type family ArgKind (b :: Bool) :: Type where
  ArgKind 'True = Bool

type DependentIdentity :: forall (b :: Bool) -> ArgKind b -> ArgKind b
type family DependentIdentity b x

-- Evidence from this declared equation is independent of the trusted rule.
type family Alias (b :: Maybe Bool) :: Bool where
  Alias ('Just b) = ExternalIdentity b
