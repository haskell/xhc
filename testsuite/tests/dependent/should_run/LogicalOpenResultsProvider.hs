{-# LANGUAGE DependentTypes, LinearTypes, LogicalTypes, MagicHash #-}

module LogicalOpenResultsProvider
  ( Nat (..), Cell, Reader (..), Fun (..), Pick (..)
  , newCell, cellValue, nothing, pick, keep, readCell, count, action, unlifted
  , anything, wrapped, applyTo
  ) where

import GHC.Exts (Int#, (+#))

data Nat = Zero | Succ Nat

-- | A handle that the caller must use linearly.
data Cell a where
  Cell :: a -> Cell a

newCell :: a -> Cell a
newCell x = Cell x

cellValue :: Cell a -> a
cellValue (Cell x) = x

newtype Reader a = Reader { runReader :: Nat %L -> a }

newtype Fun a = Fun (Nat %L -> a)

class Pick a where
  choose :: Bool %L -> a

instance Pick Int where
  choose b = if b then 1 else 0

-- An open type with a known head.
nothing :: forall a. Bool %L -> Maybe a
nothing _unused = Nothing

-- A function result. The later arguments are programmatic.
pick :: forall a. Bool %L -> a -> a -> a
pick b x y = if b then x else y

keep :: Bool %L -> Bool %1 -> Bool
keep _unused b = b

-- The result type mentions type variables and has a linear argument.
readCell :: forall a b. Nat %L -> b -> Cell a %1 -> (b, Cell a)
readCell _unused tag cell = (tag, cell)

-- The result is a second logical arrow.
count :: Nat %L -> Nat %L -> Int
count m n = size m + size n
  where
    size :: Nat -> Int
    size Zero = 0
    size (Succ k) = 1 + size k

action :: Nat %L -> IO ()
action n = print (count n Zero)

unlifted :: Nat %L -> Int#
unlifted n = case n of
  Zero -> 0#
  Succ _ -> 1# +# 1#

anything :: forall f a. (a -> f a) -> a -> (Nat %L -> f a)
anything f x _unused = f x

wrapped :: Reader Int
wrapped = Reader (\n -> count n n)

applyTo :: forall a. Nat %L -> (Nat %L -> a) -> a
applyTo n f = f n
