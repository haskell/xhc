module Main where

import NativeDependentProfCore (runProfCore)
import NativeDependentProfScoped (runScopedProf)

main :: IO ()
main = print (runProfCore, runScopedProf)
