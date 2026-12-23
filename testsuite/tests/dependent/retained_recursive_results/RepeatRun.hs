{-# LANGUAGE DependentTypes #-}
module Main where

import RepeatProvider (N (..), Vec (..), repeatVec)

tags :: Vec a n -> [Bool]
tags VNil = []
tags (VCons Z _ xs) = False : tags xs
tags (VCons (S _ _) _ xs) = True : tags xs

main :: IO ()
main = print (tags (repeatVec (S Z (S (S Z Z) Z)) (error "forced payload" :: Bool)))
