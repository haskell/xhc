{-# LANGUAGE BangPatterns, DependentTypes, Strict #-}
module NativeStrictImportedIndexedMatch where

import Data.Type.Equality ((:~:)(Refl))
import NativeStrictImportedIndexedProvider

inspect :: foreach (n :: Nat) (x :: Wrapped (Succ n)) -> Bool -> x :~: x
inspect _ (Wrap True) _ = Refl
inspect _ (Wrap False) _ = Refl
inspect _ Other _ = Refl

boxedStrict, boxedLazy, boxedExplicit :: (Bool :~: Bool) -> Bool
boxedStrict _ = True
boxedLazy ~_ = True
boxedExplicit !_ = True
