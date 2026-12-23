{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GAcoDTs #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes #-}

module RefinedSurfaceProvider (Nat(..), Prefix, makePrefix, peek, rest, polymorphic, Linked, linked, witness) where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))

data Nat = Zero | Succ Nat

data Prefix (n :: Nat) a where
  peek :: Prefix ('Succ n) a -> a
  rest :: Prefix ('Succ m) a -> Prefix m a
  polymorphic :: Prefix ('Succ n) a -> (forall (n :: Type). Proxy n -> Proxy n)

{-# NOINLINE makePrefix #-}
makePrefix :: a -> Prefix n a
peek (makePrefix x) = x
rest (makePrefix x) = makePrefix x
polymorphic (makePrefix _) = \p -> p

{-# NOINLINE peek #-}
{-# NOINLINE rest #-}
{-# NOINLINE polymorphic #-}

data Linked (i :: Nat) (j :: Nat) where
  witness :: Linked ('Succ j) j -> Proxy j

linked :: () -> Linked i j
witness (linked _) = Proxy
