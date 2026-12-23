{-# LANGUAGE DependentTypes #-}
module Main (main) where

import Callee (Ix (Token), OutPair (ResultPair), producePair)
import Caller (forwardSwap)

inspect :: OutPair b -> (Bool, Bool)
inspect (ResultPair left right) = (left, right)

main :: IO ()
main = print (inspect (forwardSwap True (Token True) (Token False)),
              inspect (producePair @True (Token True) (Token False)))
