{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeOperators #-}

-- | Packing and unpacking retained sums whose payload is a foreach function.
module RetainedSumForeachPayload where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))
import GHC.Sigma (Sigma (..), withSigma)

data Nat = Zero | Succ Nat

type AllEq = some (c :: Nat) | (foreach (n :: Nat) -> n :~: n)

type PolyAllEq a = some (c :: Nat) | (foreach (x :: a) -> x :~: x)

useDirect :: AllEq -> foreach (m :: Nat) -> m :~: m
useDirect (Pair _ k) m = k m

useWithSigma :: AllEq -> foreach (m :: Nat) -> m :~: m
useWithSigma s m = withSigma s (\_ k -> k m)

usePoly :: forall a. PolyAllEq a -> foreach (x :: a) -> x :~: x
usePoly (Pair _ k) x = k x

allRefl :: foreach (n :: Nat) -> n :~: n
allRefl _ = Refl

mkAllEqVar :: AllEq
mkAllEqVar = Pair Zero allRefl

mkAllEqLam :: AllEq
mkAllEqLam = Pair Zero (\_ -> Refl)

mkAllEqCases :: AllEq
mkAllEqCases = Pair Zero (\case Zero -> Refl; Succ _ -> Refl)

mkPolyAllEq :: forall a. PolyAllEq a
mkPolyAllEq = Pair Zero (\_ -> Refl)

data TerminalMor (a :: Type) where
  MkTerminalMor :: (some (u :: a) | (foreach (v :: a) -> v :~: u)) -> TerminalMor a

termDirect :: TerminalMor a -> foreach (f :: a) -> foreach (g :: a) -> f :~: g
termDirect (MkTerminalMor (Pair _ uniq)) f g = case uniq f of
  Refl -> case uniq g of
    Refl -> Refl

termWithSigma :: TerminalMor a -> foreach (f :: a) -> foreach (g :: a) -> f :~: g
termWithSigma (MkTerminalMor s) f g =
  withSigma s (\_ uniq -> case uniq f of Refl -> case uniq g of Refl -> Refl)
