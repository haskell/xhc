{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
{-# OPTIONS_GHC -Wno-inline-rule-shadowing #-}
module NativeLocalListLitRecRuleFail where

import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)

insertBy :: (a -> a -> Ordering) -> a -> List a -> List a
insertBy _ x [] = [x]
insertBy cmp x (y : ys) = insertAt (cmp x y) cmp x y ys

insertAt :: Ordering -> (a -> a -> Ordering) -> a -> a -> List a -> List a
insertAt GT cmp x y ys = y : insertBy cmp x ys
insertAt LT _ x y ys = x : y : ys
insertAt EQ _ x y ys = x : y : ys

{-# RULES "badInsertBy" forall cmp x xs. insertBy cmp x xs = [] #-}

ltCase ::
    forall a.
    foreach (cmp :: a -> a -> Ordering) ->
    foreach (x :: a) -> foreach (y :: a) -> foreach (ys :: List a) ->
    cmp x y :~: LT -> insertBy cmp x (y : ys) :~: (x : y : ys)
ltCase _ _ _ _ Refl = Refl
