{-# LANGUAGE DependentTypes, LogicalTypes #-}
{-# LANGUAGE LinearTypes #-}

module Main (main) where

import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (U)
import qualified GHC.TerminationMode as Mode
import SystemDEProgrammaticOff (keepExistingArrow)
import SystemDEProgrammaticProvider
import SystemDEProgrammaticShadow (shadowedL, shadowedP)

mixed :: Int %1 %Mode.P %U -> Int
mixed n = n

mixedReordered :: Int %U %Mode.P %1 -> Int
mixedReordered n = n

retainedLinear :: foreach (b %Mode.P %1 :: Bool) -> (Bool, Tag b)
retainedLinear b = (b, Tag)

main :: IO ()
main =
  case (shadowedL, shadowedP, retainedAlias True, retainedFallback False, retainedLinear True) of
    (Refl, Refl, Tag, Tag, (b, Tag)) -> do
      print (throughAlias 10, throughFallback 20)
      print (mixed 31, mixedReordered 32, keepExistingArrow 33, b)
