{-# LANGUAGE BangPatterns, DataKinds, DependentTypes, GADTs, LinearTypes, PolyKinds, ScopedTypeVariables, TypeFamilies #-}
module NativeNewtypeEdgeCasesFail where

import Data.Kind (Type)

data Nat = Z | S Nat

natToInt :: Nat -> Int
natToInt Z     = 0
natToInt (S n) = 1 + natToInt n

newtype Wrap = MkWrap Nat
newtype WrapT a = MkWrapT a
data Pair a b = MkPair a b

type family Id (a :: Type) :: Type where
  Id a = a

data Proxy' (x :: k) = MkProxy'
data WAny (p :: Pair Wrap Bool) = MkWAny Int

useWAny :: WAny p %1 -> Int
useWAny (MkWAny k) = k

-- 1. Blocker 2a: lazy nested newtype subpattern with distinct binders before %1
-- must be rejected cleanly (no group_linear_rows tcLookupId panic).
badLazyNestedGroup :: foreach (p :: Pair Wrap Bool) -> WAny p %1 -> Bool %1 -> Int
badLazyNestedGroup (MkPair (MkWrap x) _) t True  = useWAny t + natToInt x
badLazyNestedGroup (MkPair (MkWrap y) _) t False = useWAny t + natToInt y

-- 2. Blocker 2b: lazy nested newtype subpattern alongside wildcard before %1
-- must be rejected cleanly (no linearTreesDisjoint bypass / linear Core Lint error).
badLazyNestedDisjoint :: foreach (p :: Pair Wrap Bool) -> WAny p %1 -> Int
badLazyNestedDisjoint (MkPair (MkWrap _) True) t = useWAny t + 1
badLazyNestedDisjoint (MkPair _ False)         t = useWAny t + 2

-- 3. Blocker 5: SigPat on banged newtype leaf must be rejected cleanly
-- (no matchNewtypeCon pprPanic or silent binder drop under AsPat).
badBangSig :: foreach (w :: Wrap) -> Proxy' w -> Int
badBangSig !(MkWrap (n :: Id Nat)) _ = natToInt n

badBangAsSig :: foreach (w :: Wrap) -> Proxy' w -> Nat
badBangAsSig !(MkWrap a@(n :: Id Nat)) _ = a

badBangGivenSig :: forall a. (a ~ Nat) => foreach (w :: WrapT a) -> Proxy' w -> Int
badBangGivenSig !(MkWrapT (n :: Nat)) _ = natToInt n
