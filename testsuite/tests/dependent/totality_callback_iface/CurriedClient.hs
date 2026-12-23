{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

module CurriedClient (Sig(..), Tree(..), curriedStep) where

import CallbackProvider (scanFields)
import GHC.List (List)

data Sig = ObserveLeaves | IgnoreLeaves
data Tree = Leaf | Branch (List Tree)

-- The callback already has one value argument before it reaches scanFields.
curriedStep :: foreach (sig :: Sig) (e :: Tree) -> Maybe Tree
curriedStep ObserveLeaves Leaf = Just Leaf
curriedStep IgnoreLeaves Leaf = Nothing
curriedStep sig (Branch es) = scanFields (fieldObservation sig) False es

fieldObservation :: foreach (sig :: Sig) (e :: Tree) -> Maybe Tree
fieldObservation sig e = curriedStep sig e
