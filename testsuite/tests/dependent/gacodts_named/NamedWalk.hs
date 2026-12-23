{-# LANGUAGE DependentTypes #-}

module NamedWalk where

import NamedProvider (Stream(Cons))

{-# TOTAL walk #-}
walk :: Stream a -> Bool
walk (Cons _ xs) = walk xs
