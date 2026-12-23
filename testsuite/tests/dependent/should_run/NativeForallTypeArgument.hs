{-# LANGUAGE DependentTypes, ImpredicativeTypes #-}
module Main where

import GHC.Tuple (Unit)

data T a = MkT

g :: forall a -> Int -> T a
g _ _ = MkT

-- GHC Proposal #378 (section 4.7): this instantiates a with forall b. b -> b.
u :: T (forall b. b -> b)
u = g (forall b. b->b) 3

-- The forall binds b in term syntax. b is not a runtime index.
v :: T (forall b. Maybe b)
v = g (forall b. Maybe b) 4

main :: IO Unit
main = case u of
  MkT -> case v of
    MkT -> putStrLn "ok"
