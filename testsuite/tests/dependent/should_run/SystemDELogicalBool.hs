module Main (main) where

import SystemDELogicalBoolProvider

applyTrue :: LogicalBool -> Bool
applyTrue f = f True

main :: IO ()
main = print (truth False, applyTrue forward, select False True)
