{-# LANGUAGE DependentTypes, LinearTypes, MagicHash #-}

module Main (main) where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Coerce (coerce)
import GHC.Exts (Int (I#))
import LogicalOpenResultsProvider


linearRead :: Cell Int %1 -> (Char, Cell Int)
linearRead cell = readCell (Succ (Succ Zero)) 'r' cell

main :: IO ()
main = do
  print (nothing True :: Maybe Int, nothing False :: Maybe Char)
  -- The unused programmatic argument stays lazy.
  print (pick True 'a' (error "unused branch"), pick False (error "unused branch") (2 :: Int))
  let partial = pick False 'x'
  print (map partial "yz")
  print (keep True False)
  case linearRead (newCell 7) of
    (tag, cell) -> print (tag, cellValue cell)
  print (count (Succ Zero) (Succ (Succ Zero)))
  print ((count (Succ Zero)) Zero, applyTo (Succ Zero) (count (Succ Zero)))
  action (Succ (Succ (Succ Zero)))
  print (I# (unlifted (Succ Zero)))
  print (anything Just 'f' Zero)
  print (runReader wrapped (Succ Zero))
  print (choose True + (choose False :: Int))
  print (applyTo (Succ Zero) (\n -> count n Zero))
  -- The mode survives a change of representation in the result.
  case coerce wrapped :: Fun Int of
    Fun f -> print (f (Succ (Succ Zero)))
  -- The result is programmatic. It can diverge when it is demanded.
  result <- try (evaluate (pick True (error "demanded branch") 'c'))
  case result of
    Left err -> putStrLn ("raised " ++ takeWhile (/= '\n') (show (err :: ErrorCall)))
    Right c -> print c
