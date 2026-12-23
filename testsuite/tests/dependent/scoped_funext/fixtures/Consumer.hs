module Main where

import DynamicProvider (dynamicPair)
import Indexed (Nat(..), example, observe12, pointwisePair)
import ProgrammaticClient (checked)

main :: IO ()
main = do
  print (observe12 (pointwisePair (S Z) (S (S Z)) example))
  print (observe12 (dynamicPair (S Z) (S (S Z)) example))
  print checked
