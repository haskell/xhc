{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, GADTs, TypeFamilies, TypeOperators #-}
module LogicalRetainedEnumProvider
  ( Colour(..), tag, forward, Nat(..), tagNat, forwardSucc, Plus, plusZero, plusZeroRows,
    tagMaybe, present, tagList
  ) where

import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))

data Colour = Red | Green

{-# NOINLINE tag #-}
tag :: foreach (c %L :: Colour) -> Proxy c
tag c = Proxy

forward :: foreach (c %L :: Colour) -> Proxy c
forward c = tag c

{-# NOINLINE tagMaybe #-}
tagMaybe :: foreach (flag %L :: Maybe Bool) -> Proxy flag
tagMaybe _ = Proxy

present :: foreach (b %L :: Bool) -> Proxy ('Just b)
present b = tagMaybe (Just b)

data Nat = Zero | Succ Nat

{-# NOINLINE tagList #-}
tagList :: foreach (ns %L :: [[Nat]]) -> Proxy ns
tagList _ = Proxy

{-# NOINLINE tagNat #-}
tagNat :: foreach (n %L :: Nat) -> Proxy n
tagNat _ = Proxy

forwardSucc :: foreach (n %L :: Nat) -> Proxy ('Succ n)
forwardSucc n = tagNat (Succ n)

type family Plus (n :: Nat) (m :: Nat) :: Nat where
  Plus 'Zero m = m
  Plus ('Succ n) m = 'Succ (Plus n m)

{-# NOINLINE plusZero #-}
plusZero :: foreach (n %L :: Nat) -> Plus n 'Zero :~: n
plusZero n = case n of
  Zero -> Refl
  Succ k -> case plusZero k of Refl -> Refl

{-# NOINLINE plusZeroRows #-}
plusZeroRows :: foreach (n %L :: Nat) -> Plus n 'Zero :~: n
plusZeroRows Zero = Refl
plusZeroRows (Succ k) = case plusZeroRows k of Refl -> Refl
