{-# LANGUAGE DependentTypes #-}
-- A Haskell 98 program. Functions with constructor patterns use derived
-- instances of the same module, and main calls them.
module Main where

data Colour = Red | Green deriving Show

-- No early function uses Shape, so its instance stays in the rest group.
data Shape = Circle | Square deriving Show

-- Show Outer needs Show Inner.
data Inner = A | B deriving Show
data Outer = Outer Inner deriving Show

name :: Colour -> String
name Red = "red"
name c   = show c

describe :: Outer -> String
describe (Outer A) = "a"
describe o         = show o

main = do
  putStrLn (name Red)
  putStrLn (name Green)
  putStrLn (describe (Outer B))
  print Square
