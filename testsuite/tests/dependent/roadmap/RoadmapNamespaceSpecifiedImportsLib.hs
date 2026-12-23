-- Library module for the test RoadmapNamespaceSpecifiedImports.
{-# LANGUAGE TypeOperators #-}
module RoadmapNamespaceSpecifiedImportsLib where

data T = MkT Int

type a +++ b = Either a b

x :: Int
x = 4
