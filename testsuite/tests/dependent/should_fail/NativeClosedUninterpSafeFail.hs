{-# LANGUAGE DataKinds, DependentTypes, NoGeneralizedNewtypeDeriving, Safe #-}
{-# LANGUAGE ScopedTypeVariables, TypeOperators #-}
module NativeClosedUninterpSafeFail where

import Data.Char (toUpper)
import Data.Type.Equality ((:~:)(..))

-- Reflexivity remains accepted under Safe Haskell.
okRefl :: forall (c :: Char). (c ~ 'q') => toUpper c :~: toUpper c
okRefl = Refl

-- Compile-time execution must stay blocked under Safe Haskell.
badSafe :: forall (c :: Char). (c ~ 'q') => toUpper c :~: 'Q'
badSafe = Refl
