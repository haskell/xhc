{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Main (main, fromCase) where

import Control.Exception (ErrorCall, evaluate, try)
import GHC.TerminationMode (L)

{-# NOINLINE erased #-}
erased :: forall (bit %L :: Bool). Bool
erased = True

{-# NOINLINE through #-}
through :: Bool %L -> Bool
through bit = erased @bit

{-# NOINLINE fromCase #-}
fromCase :: (Bool %L -> Bool) -> Bool -> Bool
fromCase consume bit = case bit of
  False -> consume False
  True -> consume True

main :: IO ()
main = do
  print (fromCase through False, fromCase through True)
  result <- try @ErrorCall (evaluate (fromCase through (error "bottom scrutinee")))
  case result of
    Left _ -> putStrLn "bottom scrutinee demanded"
    Right _ -> error "bottom scrutinee was discarded"
