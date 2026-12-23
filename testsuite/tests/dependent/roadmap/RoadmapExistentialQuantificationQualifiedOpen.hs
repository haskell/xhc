-- Roadmap card existential-quantification: implicit opening of a qualified pair C /\ t in applications.
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.Exists

mk :: Bool -> exists a. Show a /\ a
mk True = (1 :: Int)
mk False = "s"

showIt :: (exists a. Show a /\ a) -> String
showIt x = show x

main :: IO Unit
main = do
  putStrLn (showIt (mk True))
  putStrLn (show (mk False))
