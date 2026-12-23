{-# LANGUAGE DependentTypes #-}
-- Negative control: a missing instance is still an error.
module Main where

data Colour = Red | Green

name :: Colour -> String
name Red = "red"
name c   = show c

main = putStrLn (name Green)
