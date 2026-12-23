{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

module RefedClient (Tree(..), repeatResult) where

import CallbackProvider (scanRefed)
import GHC.List (List)

data Tree = Leaf | Branch (List Tree)

-- repeatResult (Branch [Leaf]) observes the smaller Leaf, then the original
-- branch returned by that observation. The second call makes no progress.
repeatResult :: foreach (e :: Tree) -> Maybe Tree
repeatResult Leaf = Just (Branch [Leaf])
repeatResult (Branch es) = scanRefed repeatResult False es
