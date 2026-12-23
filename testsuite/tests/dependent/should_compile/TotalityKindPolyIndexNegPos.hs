{-# LANGUAGE DependentTypes, DataKinds, GADTs, PolyKinds, StandaloneKindSignatures #-}
module TotalityKindPolyIndexNegPos where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))
import Data.Void (Void)
import GHC.Exts (Matchability)

data Mem (y :: t) (ys :: [t]) where
  MemHere  :: Mem y (y ': ys)
  MemThere :: Mem y ys -> Mem y (z ': ys)

type Any :: forall {a} {m :: Matchability}. (a %m -> Type) -> [a] -> Type
data Any p xs where
  Here  :: forall {a} {m :: Matchability} {p :: a %m -> Type} {x :: a} {xs :: [a]}.
           p x -> Any p (x ': xs)
  There :: forall {a} {m :: Matchability} {p :: a %m -> Type} {x :: a} {xs :: [a]}.
           Any p xs -> Any p (x ': xs)

type Elem x xs = Any ((:~:) x) xs
type Not p = p -> Void

-- Recursive kind-polymorphic GADT with index-only negative witness Mem,
-- plus control cases RecV (negative field free of y) and RecB (fixed kind).
data RecV (ys :: [t]) where
  RecVNil  :: RecV '[]
  RecVCons :: (Void -> Void) -> RecV ys -> RecV (y ': ys)

data RecY (ys :: [t]) where
  RecYNil  :: RecY '[]
  RecYCons :: (Mem y '[y] -> Void) -> RecY ys -> RecY (y ': ys)

data RecB (ys :: [Bool]) where
  RecBNil  :: RecB '[]
  RecBCons :: (Mem y '[y] -> Void) -> RecB ys -> RecB (y ': ys)

-- Non-recursive wrappers around index-only witnesses (concrete fallback).
data RecPair (ys :: [t]) where
  RecPairNil  :: RecPair '[]
  RecPairCons :: ((Mem y '[y], Int) -> Void) -> RecPair ys -> RecPair (y ': ys)

data RecEither (ys :: [t]) where
  RecEitherNil  :: RecEither '[]
  RecEitherCons :: (Either (Mem y '[y]) (y :~: z) -> Void) -> RecEither ys -> RecEither (y ': z ': ys)

-- Non-recursive kind-polymorphic GADT with index-only negative witness Mem.
data NoRecY (ys :: [t]) where
  NoRecYNil  :: NoRecY '[]
  NoRecYCons :: (Mem y '[y] -> Void) -> NoRecY (y ': ys)

-- Kind-polymorphic Distinct using higher-order Any ((:~:) y) ys.
data Distinct (ys :: [t]) where
  DistinctNil  :: Distinct '[]
  DistinctCons :: Not (Elem y ys) -> Distinct ys -> Distinct (y ': ys)

-- Negative propositional equality witness on kind-polymorphic existential indices.
data NeqPair (ys :: [t]) where
  NeqNil  :: NeqPair '[]
  NeqCons :: ((y :~: z) -> Void) -> NeqPair ys -> NeqPair (y ': z ': ys)

-- Dependent function domain over index-only witness Mem.
data DepNegY (ys :: [t]) where
  DepNegNil  :: DepNegY '[]
  DepNegCons :: (foreach (p :: Mem y '[y]) -> Void) -> DepNegY ys -> DepNegY (y ': ys)

{-# TOTAL tailRecV #-}
tailRecV :: RecV (y ': ys) -> RecV ys
tailRecV (RecVCons _ d) = d

{-# TOTAL tailRecY #-}
tailRecY :: RecY (y ': ys) -> RecY ys
tailRecY (RecYCons _ d) = d

{-# TOTAL tailRecB #-}
tailRecB :: RecB (y ': ys) -> RecB ys
tailRecB (RecBCons _ d) = d

{-# TOTAL tailRecPair #-}
tailRecPair :: RecPair (y ': ys) -> RecPair ys
tailRecPair (RecPairCons _ d) = d

{-# TOTAL tailRecEither #-}
tailRecEither :: RecEither (y ': z ': ys) -> RecEither ys
tailRecEither (RecEitherCons _ d) = d

{-# TOTAL elimNoRecY #-}
elimNoRecY :: NoRecY (y ': ys) -> Mem y '[y] -> Void
elimNoRecY (NoRecYCons f) p = f p

{-# TOTAL tailDistinct #-}
tailDistinct :: Distinct (y ': ys) -> Distinct ys
tailDistinct (DistinctCons _ d) = d

{-# TOTAL tailNeqPair #-}
tailNeqPair :: NeqPair (y ': z ': ys) -> NeqPair ys
tailNeqPair (NeqCons _ d) = d

{-# TOTAL tailDepNegY #-}
tailDepNegY :: DepNegY (y ': ys) -> DepNegY ys
tailDepNegY (DepNegCons _ d) = d
