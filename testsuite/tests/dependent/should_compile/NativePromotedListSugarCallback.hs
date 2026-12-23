{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module NativePromotedListSugarCallback where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl))
import GHC.List (List)

singleton :: Bool -> List Bool
singleton x = [x]

namedCallback :: [b | b <- [False,True]] :~: concatMap singleton [False,True]
namedCallback = Refl

-- The expanded comprehension can pass its constructor-only lambda to an
-- imported higher-order function.
preludeCallback :: concatMap (\b -> [b]) [False,True] :~: [False,True]
preludeCallback = Refl

-- The same expansion also works with a monomorphic source function.
applyBool :: (Bool -> List Bool) -> List Bool
applyBool f = f True

sourceCallback :: applyBool (\b -> [b]) :~: [True]
sourceCallback = Refl

-- Inspect one list cell returned by the callback without inspecting its
-- element. The argument stays abstract across both applications.
headCallback :: (Bool -> List Bool) -> Bool -> List Bool
headCallback f b = case f b of
  []    -> []
  x : _ -> [x]

openCallback :: forall (b :: Bool). Proxy b -> headCallback (\x -> [x]) b :~: [b]
openCallback _ = Refl
