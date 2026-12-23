{-# LANGUAGE GAcoDTs #-}

module SplitClient (first, second, observeLocal) where

import qualified Observers as O (Stream, hd, tl)
import qualified Storage as S (Stream(Cons))

data Local a where
  hd :: Local a -> a
  tl :: Local a -> Local a

{-# NOINLINE first #-}
first :: Bool -> O.Stream Bool
O.hd (first x) = x
O.tl (first x) = error "first tail demanded"

local :: Bool -> Local Bool
hd (local x) = x
tl (local x) = local (not x)

{-# NOINLINE second #-}
second :: Bool -> O.Stream Bool
O.tl (second x) = first (not x)
O.hd (second x) = error "second head demanded"

observeLocal :: Bool -> Bool
observeLocal x = hd (tl (local x))
