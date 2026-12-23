{-# LANGUAGE DependentTypes #-}
module CoinductiveIfaceClient where

import CoinductiveIfaceProvider

data Nat = Zero | Succ Nat

{-# TOTAL headS #-}
headS :: Stream a -> a
headS = shead

{-# TOTAL takeS #-}
takeS :: Nat -> Stream a -> [a]
takeS Zero     _            = []
takeS (Succ n) (SCons x xs) = x : takeS n xs
