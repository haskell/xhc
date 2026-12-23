{-# LANGUAGE DataKinds, DependentTypes, GADTs, LogicalTypes #-}
{-# LANGUAGE ScopedTypeVariables, TypeApplications #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.List (isPrefixOf)
import GHC.TerminationMode (L)

data Tagged (b :: Bool) where
  Tagged :: Int -> Tagged b

{-# NOINLINE erased #-}
erased :: forall (b %L :: Bool). Tagged b
erased = Tagged 11

{-# NOINLINE continue #-}
continue :: forall (b :: Bool). Tagged b -> Int
continue (Tagged n) = n

{-# NOINLINE accepts #-}
accepts :: Bool %L -> Bool
accepts b = not b

{-# NOINLINE erasedOnly #-}
erasedOnly :: Bool -> Int
erasedOnly p = case p of
  b@False -> continue @b (erased @b)
  b@True  -> continue @b (erased @b)

{-# NOINLINE ordinary #-}
ordinary :: Bool -> Bool
ordinary p = case p of
  b@False -> accepts b
  b@True  -> accepts b

nested :: Bool -> Bool -> (Bool, Bool)
nested p q = case p of
  b@True -> case q of
    c@False -> (accepts b, accepts c)
    _       -> (accepts b, False)
  _      -> (False, False)

data Flag = On

{-# NOINLINE erasedFlag #-}
erasedFlag :: forall (f %L :: Flag). Int
erasedFlag = 11

{-# NOINLINE oneConstructor #-}
oneConstructor :: Flag -> Int
oneConstructor input = case input of
  f@On -> erasedFlag @f

checkDemand :: (a -> Int) -> IO ()
checkDemand run = do
  result <- try (evaluate (run (error "mobile scrutinee")))
  case result of
    Left (e :: ErrorCall) | "mobile scrutinee" `isPrefixOf` show e ->
      putStrLn "scrutinee demanded"
    _ -> error "lost scrutinee demand"

main :: IO ()
main = do
  print (erasedOnly False, erasedOnly True, ordinary False, ordinary True, nested True False)
  print (oneConstructor On)
  checkDemand erasedOnly
  checkDemand oneConstructor
