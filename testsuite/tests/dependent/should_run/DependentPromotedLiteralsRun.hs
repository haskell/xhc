{-# LANGUAGE DependentTypes, NegativeLiterals, NoListTuplePuns #-}
module Main where

import Data.Proxy (Proxy (Proxy))
import GHC.Tuple (Unit)

incBig :: foreach (n :: Integer) -> Proxy n -> Integer
incBig n _ = n + 1

scaleDouble :: foreach (d :: Double) -> Proxy d -> Double
scaleDouble d _ = d * 2

scaleFloatVal :: foreach (f :: Float) -> Proxy f -> Float
scaleFloatVal f _ = f * 2

main :: IO Unit
main = do
  print (incBig 1267650600228229401496703205376 (Proxy :: Proxy (1267650600228229401496703205376 :: Integer)))
  print (incBig (-1267650600228229401496703205376) (Proxy :: Proxy (-1267650600228229401496703205376 :: Integer)))
  print (scaleDouble 2.5 (Proxy :: Proxy 2.5))
  print (scaleDouble (-2.5) (Proxy :: Proxy (-2.5 :: Double)))
  print (scaleDouble 3 (Proxy :: Proxy (3.0 :: Double)))
  print (scaleFloatVal 1.5 (Proxy :: Proxy (1.5 :: Float)))
  print (scaleFloatVal (-1.5) (Proxy :: Proxy (-1.5 :: Float)))
