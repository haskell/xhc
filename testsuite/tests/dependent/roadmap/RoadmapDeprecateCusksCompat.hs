-- Roadmap card deprecate-cusks: -Wcompat includes -Wcusks, so this module fails with -Wcompat -Werror.
-- Desired: GHC rejects this module with the diagnostic code in the .stderr file.
-- This works now; the test guards it.
{-# LANGUAGE Haskell2010, PolyKinds, KindSignatures #-}
module RoadmapDeprecateCusksCompat where

import Data.Kind (Type)

-- Polymorphic recursion that relies on a CUSK.
data T (f :: k -> Type) (a :: k) = MkT (f a) (T Maybe Int)
