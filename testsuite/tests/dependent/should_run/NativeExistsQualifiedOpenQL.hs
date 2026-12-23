{-# LANGUAGE DependentTypes, ImpredicativeTypes #-}
module Main where

import GHC.Exists
import GHC.Tuple (Unit)

-- Regression coverage under ImpredicativeTypes (Quick Look on every call):
-- nested constrained calls, bare qualified-pair function heads, and
-- constrained metavariables under constructors, tuples, and lists.

mkShow :: Bool -> exists a. Show a /\ a
mkShow True  = (1 :: Int)
mkShow False = "hi"

mkEq :: Bool -> exists a. Eq a /\ a
mkEq True  = (7 :: Int)
mkEq False = "eq"

mkPoly :: Show a => a -> exists b. Show b /\ b
mkPoly x = x

showPoly :: (exists a. Show a /\ a) -> String
showPoly x = show (mkPoly x)

mkQualHead :: Show Int /\ (Int -> String)
mkQualHead = show

eqJust :: (exists a. Eq a /\ a) -> Bool
eqJust p = Just p == Just p

main :: IO Unit
main = do
  putStrLn (showPoly (mkShow True))
  putStrLn (showPoly (mkShow False))
  putStrLn (mkQualHead 42)
  putStrLn (show (Just (mkShow True)))
  print (eqJust (mkEq True))
  putStrLn (show (mkShow True, 1 :: Int))
  putStrLn (show [mkShow True])
