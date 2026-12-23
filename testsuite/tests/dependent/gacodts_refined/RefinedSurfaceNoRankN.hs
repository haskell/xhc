{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GAcoDTs #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE NoRankNTypes #-}

module RefinedSurfaceNoRankN (Nat(..), Prefix, makePrefix, peek, rest) where

data Nat = Zero | Succ Nat

data Prefix (n :: Nat) a where
  peek :: Prefix ('Succ n) a -> a
  rest :: Prefix ('Succ n) a -> Prefix n a

{-# NOINLINE makePrefix #-}
makePrefix :: a -> Prefix n a
peek (makePrefix x) = x
rest (makePrefix x) = makePrefix x

{-# NOINLINE peek #-}
{-# NOINLINE rest #-}
