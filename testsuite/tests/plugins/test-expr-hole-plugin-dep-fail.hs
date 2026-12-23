{-# LANGUAGE DataKinds, DependentTypes, RankNTypes #-}
{-# OPTIONS_GHC -fplugin=ExprHoleFitPlugin
                -fno-show-type-of-hole-fits
                -funclutter-valid-hole-fits
                -fmax-valid-hole-fits=2 #-}
module TestExprHolePluginDepFail where

data Box (b :: Bool) = MkBox

withPoly :: (forall a. Show a => a -> String) -> b -> Int
withPoly _ _ = 0

depFn :: foreach (b :: Bool) -> Box b
depFn _ = MkBox

goodInt :: Int
goodInt = 42

testDepFail :: Int
testDepFail = _dep_fail
