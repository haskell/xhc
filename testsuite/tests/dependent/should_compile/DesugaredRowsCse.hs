{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

module DesugaredRowsCse where

import Data.Type.Equality ((:~:) (Refl))
import DesugaredRowsCseLib

countNode :: forall (n :: Nat) (t :: R n). countR ('RNode 'Z t) :~: 'S (countR t)
countNode = Refl

sizeNode :: forall (n :: Nat) (t :: R n). sizeR ('RNode 'Z t) :~: 'S (sizeR t)
sizeNode = Refl

countUNode :: forall (t :: RU). countRU ('RUNode 'Z t) :~: 'S (countRU t)
countUNode = Refl

sizeUNode :: forall (t :: RU). sizeRU ('RUNode 'Z t) :~: 'S (sizeRU t)
sizeUNode = Refl
