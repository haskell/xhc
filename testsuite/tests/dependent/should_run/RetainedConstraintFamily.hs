{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Proxy (Proxy(..))
import RetainedConstraintFamilyProv

forward :: foreach (b :: Bool) -> Known b => Proxy b -> Int
forward b p = closed b p

main :: IO ()
main = print (closed True (Proxy @True), forward False (Proxy @False))
