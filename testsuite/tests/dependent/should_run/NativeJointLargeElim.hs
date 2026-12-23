{-# LANGUAGE DependentTypes, ListTuplePuns, TypeOperators #-}
module Main where

import Data.Type.Equality ((:~:)(Refl))
import qualified NativeJointLargeElimProvider as Original
import qualified NativeJointLargeElimProviderReordered as Reordered

originalOuter :: Original.outerField Original.On :~: Original.Inner
originalOuter = Refl

originalInner :: Original.innerField Original.Off :~: Original.Outer
originalInner = Refl

reorderedOuter :: Reordered.outerField Reordered.On :~: Reordered.Inner
reorderedOuter = Refl

reorderedInner :: Reordered.innerField Reordered.Off :~: Reordered.Outer
reorderedInner = Refl

main :: IO ()
main = case (originalOuter, originalInner, reorderedOuter, reorderedInner) of
  (Refl, Refl, Refl, Refl) ->
    case (Original.outer, Original.inner, Reordered.outer, Reordered.inner) of
      (Original.MkOuter (), Original.MkInner (), Reordered.MkOuter (), Reordered.MkInner ()) ->
        putStrLn "Both declaration orders work"
