{-# LANGUAGE DataKinds, DependentTypes, GADTs, ListTuplePuns, ScopedTypeVariables #-}
module Main where

import NativeScopedBinaryProvider

eqBoth :: forall a. Eq a => foreach (x :: a) -> foreach (y :: a)
       -> (Tagged (x == y), Tagged (y == x))
eqBoth x y = (eqTagged x y, eqTagged y x)

observeEq :: Eq a => a -> a -> (Bool, Bool)
observeEq x y = case eqBoth x y of
    (Tagged a, Tagged b) -> (a, b)

observeMax :: Ord a => a -> a -> a
observeMax x y = case maxTagged x y of
    Tagged result -> result

observeAppend :: Semigroup a => a -> a -> a
observeAppend x y = case appendTagged x y of
    Tagged result -> result

observeSelect :: Select3 a => Bool -> Bool -> a -> a
observeSelect x y z = case selectTagged x y z of
    Tagged result -> result

data Asymmetric = First | Second

instance Eq Asymmetric where
    First == Second = True
    _     == _      = False

main :: IO ()
main = print (observeEq First Second, observeMax True False, observeAppend "left" "right",
              observeSelect True True False)
