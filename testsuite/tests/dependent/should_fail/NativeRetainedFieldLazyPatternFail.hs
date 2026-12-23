{-# LANGUAGE DependentTypes, ViewPatterns #-}
module NativeRetainedFieldLazyPatternFail where

import Data.Proxy (Proxy)

data Nat = Zero | Succ Nat

data DBox where
  MkD :: foreach (n :: Nat) -> Proxy n -> DBox

pre :: Nat -> Nat
pre (Succ n) = n
pre Zero = Zero

-- A lazy match does not force the field, so it cannot refine its index.
lazyField :: DBox -> Bool
lazyField (MkD ~(Succ _) _) = True

-- A view pattern matches the result of pre, not the field.
viewField :: DBox -> Bool
viewField (MkD (pre -> Succ _) _) = True
viewField _ = False
