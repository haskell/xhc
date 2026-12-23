{-# LANGUAGE DependentTypes #-}
-- The defining module exports only the types of half and notB, so an
-- importer does not reduce their calls.
module NativeBodyExportTypeOnly where

import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import NativeBodyExportProv (Nat (..), half, notB)

-- An open call.
halfStep :: Proxy n -> half (Succ (Succ n)) :~: Succ (half n)
halfStep Proxy = Refl

-- A closed call.
closedHalf :: half (Succ (Succ Zero)) :~: Succ Zero
closedHalf = Refl

-- A closed call with a finite domain.
closedNot :: notB True :~: False
closedNot = Refl
