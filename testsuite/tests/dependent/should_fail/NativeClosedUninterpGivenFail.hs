{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, ScopedTypeVariables, TypeOperators #-}
module NativeClosedUninterpGivenFail where

import Data.Char (toUpper (..))
import Data.Type.Equality ((:~:)(..))
import NativeClosedUninterpGivenProv (boomUpper (..), ruledUpper (..), secretUpper)

-- Wrong expected result after reduction.
badWrong :: forall (c :: Char). (c ~ 'q') => toUpper c :~: 'X'
badWrong = Refl

-- Argument stays open (no Given equality).
badOpen :: forall (c :: Char). toUpper c :~: 'Q'
badOpen = Refl

-- Provider withheld the function body.
badWithheld :: forall (c :: Char). (c ~ 'q') => secretUpper c :~: 'Q'
badWithheld = Refl

-- Active untrusted rewrite rule blocks reduction at -O2.
badRuled :: forall (c :: Char). (c ~ 'q') => ruledUpper c :~: 'Q'
badRuled = Refl

-- Evaluation exception stays stuck rather than crashing the compiler.
badBoom :: forall (c :: Char). (c ~ 'q') => boomUpper c :~: 'Q'
badBoom = Refl
