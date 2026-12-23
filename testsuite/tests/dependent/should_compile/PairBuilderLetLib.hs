{-# LANGUAGE DependentTypes #-}
module PairBuilderLetLib (Annotation(..), Tree(..), index(..), inner(..)) where

data Annotation = Index Bool Bool
data Tree = Leaf Annotation | Both Annotation Tree

index :: Bool -> Bool -> Annotation
index False r = Index True r
index True r = Index False r

inner :: Annotation -> Tree
inner a = Leaf a
