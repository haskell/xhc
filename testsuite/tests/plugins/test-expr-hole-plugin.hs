{-# OPTIONS_GHC -fplugin=ExprHoleFitPlugin
                -funclutter-valid-hole-fits
                -fmax-valid-hole-fits=2 -XScopedTypeVariables -XLinearTypes #-}
module TestExprHolePlugin where

fRn :: [Int] -> [Int]
fRn xs = _rn_ok

fPs :: [Int] -> [Int]
fPs xs = _ps_ok

fSub :: [Bool] -> [Int]
fSub xs = _sub_hole

fRel :: Bool -> String
fRel b = show _rel_ct

fPoly :: forall a. [a] -> [a]
fPoly xs = _poly_ok

mkPair :: Int %1 -> Int %1 -> (Int, Int)
mkPair a b = (a, b)

mkZeroPair :: Int %1 -> (Int, Int)
mkZeroPair a = (a, 0)

fLin :: Int %1 -> (Int, Int)
fLin x = _lin_dup
