{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Main where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L)
import InductionTree
import TreeMirrorSize
import TreeMirrorTwice

data Tagged (n :: Nat) a = Tagged a

retag :: forall (t %L :: Tree Bool) a.
         Tagged (size (mirror t)) a -> Tagged (size t) a
retag xs = case mirrorSize @t of Refl -> xs

main :: IO ()
main = case mirrorTwice @('Fork ('Leaf 'False) ('Fork ('Leaf 'True) ('Leaf 'False))) of
  Refl -> case retag
                   @('Fork ('Leaf 'False) ('Fork ('Leaf 'True) ('Leaf 'False)))
                   (Tagged (37 :: Int, error "unused field" :: Bool)) of
    Tagged (x, _) -> print x
