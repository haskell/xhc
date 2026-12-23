module Main (main) where

import RefinedSurfaceClient
import RefinedSurfaceProvider (makePrefix)

main :: IO ()
main = print (chosen, inResult (makePrefix True), sameWitness)
