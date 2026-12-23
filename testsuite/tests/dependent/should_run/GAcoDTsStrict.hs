{-# LANGUAGE GAcoDTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE Strict #-}

module Main (main) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Data.List (isInfixOf)
import GHC.Exts (Int(I#), Int#)

data Box where
  strict :: Box -> Bool
  lazy :: Box -> Bool

make :: Bool -> Bool -> Box
strict (make _ second) = True
lazy (make first ~second) = first

data Mixed where
  number :: Mixed -> Int

mixed :: Bool -> Int# -> Bool -> Mixed
number (mixed ~_left n ~_right) = I# n

main :: IO ()
main = do
  _ <- evaluate (make (error "first") (error "second"))
  demanded <- try (evaluate (strict (make True (error "strict argument"))))
  case demanded of
    Left exception | "strict argument" `isInfixOf` displayException (exception :: ErrorCall) ->
      putStrLn "selected strict argument"
    _ -> error "the selected observation did not force its strict argument"
  print (lazy (make True (error "lazy argument")))
  _ <- evaluate (mixed (error "outer left") 42# (error "outer right"))
  print (number (mixed (error "unused left") 42# (error "unused right")))
