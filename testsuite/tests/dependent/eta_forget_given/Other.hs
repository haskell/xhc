{-# LANGUAGE DependentTypes #-}

module Other (QB, SB) where

import Provider (Index (..), select (..), sub (..))

type QB (x :: Index) = select Var x
type SB (x :: Index) = sub Var x
