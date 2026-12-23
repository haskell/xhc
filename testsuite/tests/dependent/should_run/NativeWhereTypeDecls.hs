{-# LANGUAGE DependentTypes #-}
module Main where

import GHC.Tuple (Tuple2, Unit)

-- Draft proposal #523 allows a where block of type declarations after a
-- signature, a type synonym, and a data or newtype declaration, and a type
-- declaration among GADT constructors.

f :: Int -> c where
  c = Bool
f n = n > 0

g :: forall a. a -> p where
  p = Tuple2 a a
g x = (x, x)

type T = Tuple2 a a where
  a = Int

t :: T
t = (1, 2)

data D = MkD b | MkE { field :: b } where
  b = Int

newtype N a = MkN p where
  p = Maybe a

data G where
  b = Int
  MkG :: b -> G

main :: IO Unit
main = do
  print (f 1, g 'x', t)
  case (MkD 3, MkE 4, MkN (Just True)) of
    (MkD x, e, MkN y) -> print (x + field e, y)
    _ -> putStrLn "bad"
  case MkG 5 of
    MkG z -> print (z + 1)
