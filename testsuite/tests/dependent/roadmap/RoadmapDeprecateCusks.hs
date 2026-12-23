-- Roadmap card deprecate-cusks: -Wcusks reports a declaration that relies on a CUSK (here as an error with -Werror).
-- Expected: GHC rejects this module with the diagnostic code in the .stderr file.
{-# LANGUAGE Haskell2010, PolyKinds, KindSignatures #-}
module RoadmapDeprecateCusks where

import Data.Kind (Type)

-- Polymorphic recursion that relies on a CUSK.
data T (f :: k -> Type) (a :: k) = MkT (f a) (T Maybe Int)
