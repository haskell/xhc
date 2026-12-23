{-# OPTIONS_GHC -fplugin=ExprHoleFitPlugin
                -fno-show-type-of-hole-fits
                -funclutter-valid-hole-fits
                -fmax-valid-hole-fits=2 #-}
module TestExprHolePluginNoType where

fPs :: [Int] -> [Int]
fPs xs = _ps_ok

fSub :: [Bool] -> [Int]
fSub xs = _sub_hole
