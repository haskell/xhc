{-# LANGUAGE DependentTypes #-}
-- Section 4 of Hasochism. Match on the comparison to recover the dictionary
-- that establishes the next lower bound in each branch.
module Main (main) where

import HasochismOrderedList

merge :: OList l u -> OList l u -> OList l u
merge ONil ys = ys
merge xs ONil = xs
merge (x :< xs) (y :< ys) = case owoto x y of
  LE -> x :< merge xs (y :< ys)
  GE -> y :< merge (x :< xs) ys

main :: IO ()
main = print (values (merge left right), values (merge right left))
