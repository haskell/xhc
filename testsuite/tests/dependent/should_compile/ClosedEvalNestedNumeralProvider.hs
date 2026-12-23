{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE TypeFamilies #-}

module ClosedEvalNestedNumeralProvider (N (..), Box (..), twoMore (..)) where

import GHC.TypeNats.Experimental (FromNatural)

data N = Z | S N

type instance FromNatural N 1 = S Z

data Box = MkBox N

twice :: (a -> a) -> a -> a
twice f x = f (f x)

twoMore :: Box -> N
twoMore (MkBox n) = twice S n
