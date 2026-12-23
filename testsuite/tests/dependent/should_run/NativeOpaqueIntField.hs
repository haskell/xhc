{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Proxy (Proxy (Proxy))
import GHC.Tuple (Unit)
import NativeOpaqueIntFieldProvider

getB :: T -> Int
getB (MkT b _) = b

-- The field index b is the runtime Id b.
viaField :: T -> Int
viaField (MkT b p) = useP b p

main :: IO Unit
main = do
  let k = 41 :: Int
      t = MkT k Proxy
      x = 1.5 :: Double
      y = 7 :: Integer
  print (getB t, viaField t)
  case MkD x y Proxy of
    MkD d i _ -> print (d, i)
