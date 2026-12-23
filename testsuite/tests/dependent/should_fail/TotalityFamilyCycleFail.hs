{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- A cycle that goes through equations of type families only. No module sees the
-- whole cycle, and this module unfolds no family. Every proof loops.
module TotalityFamilyCycleFail where

import Data.Type.Equality ((:~:) (..))
import TotalityFamilyCycleFailFams
import TotalityFamilyCycleFailA
import TotalityFamilyCycleFailB
import TotalityFamilyCycleFailC

-- Two open families.
w1 :: F () -> Falso
w1 x = unF x (toG x)

{-# TOTAL badOpen #-}
badOpen :: Falso
badOpen = w1 (mkF (\g -> w1 (fromG g)))

-- The negative occurrence is in the equation of a closed family.
w2 :: Closed () -> Falso
w2 x = unClosed x (toFBool (toGBool x))

{-# TOTAL badClosed #-}
badClosed :: Falso
badClosed = w2 (mkClosed (\y -> w2 (fromGBool (fromFBool y))))

-- A later equation puts the argument of a stuck application to the left of an arrow.
w3 :: F Int -> Falso
w3 x = unNeg @(G Int) (fromFInt x) (toGInt x)

{-# TOTAL badArgument #-}
badArgument :: Falso
badArgument = w3 (toFInt (mkNeg @(G Int) (\y -> w3 (fromGInt y))))

-- The types of the cast do not show which equation it uses.
w4 :: F () -> Falso
w4 x = unFAt Refl x (toG x)

{-# TOTAL badLocal #-}
badLocal :: Falso
badLocal = w4 (mkF (\g -> w4 (fromG g)))
