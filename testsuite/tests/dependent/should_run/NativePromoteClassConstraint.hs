{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main (main) where

import GHC.Tuple (Unit)
import NativePromoteClassConstraintProvider

data Bit = B0 | B1

instance Size Bit where
  size B0 = Z
  size B1 = S Z

callBool :: foreach (x :: Bool) -> Vec (size x) Char -> Int
callBool x v = g x v

caseBool :: Bool -> Int
caseBool b = case b of
  True  -> g b ('a' :> VNil)
  False -> g b VNil

main :: IO Unit
main = do
  print (g True ('a' :> VNil))
  print (g False VNil)
  print (g (S Z) ('b' :> VNil))
  print (g (S (S Z)) ('a' :> 'b' :> VNil))
  let t = True
      n = S Z
  print (g t ('c' :> VNil))
  print (g n ('d' :> VNil))
  print (callBool True ('e' :> VNil))
  print (callBool False VNil)
  print (caseBool True)
  print (caseBool False)
  print (wrapPoly True ('f' :> VNil))
  print (wrapSub True ('g' :> VNil))
  print (h True ('h' :> VNil))
  print (h False VNil)
  print (g B1 ('x' :> VNil))
  print (g B0 VNil)
