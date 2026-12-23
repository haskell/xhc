{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE StandaloneKindSignatures #-}
module Main where

import Data.Kind (Type)
import GHC.Matchability (Matchability (..))

-- Existential GADT with an existential type variable {w}.
data SomeRel (a :: Type) (x :: Type) (y :: Type) (relF :: x -> y -> a -> Type) (v :: x) (r :: a) where
  MkSomeRel ::
    forall (a :: Type) (x :: Type) (y :: Type) (relF :: x -> y -> a -> Type) {v :: x} {w :: y} {r :: a}.
    relF v w r -> SomeRel a x y relF v r

-- Existential GADT with a retained foreach field.
data RelWithWitness (a :: Type) (x :: Type) (y :: Type) (relH :: x -> y -> a -> Type) (v :: x) (w :: y) where
  MkRelWithWitness ::
    forall (a :: Type) (x :: Type) (y :: Type) (relH :: x -> y -> a -> Type) (v :: x) (w :: y).
    foreach (r :: a) -> relH v w r -> RelWithWitness a x y relH v w

-- Wrapper quantifying a matchability-polymorphic binary relation.
type PolyGr :: forall (x :: Type) -> forall (y :: Type) -> forall {m :: Matchability}. (x %m -> y %m -> Type) -> Type
data PolyGr x y gr where
  MkPolyGr ::
    forall (x :: Type) (y :: Type) {m :: Matchability} (gr :: x %m -> y %m -> Type).
    (foreach (v :: x) (w :: y) -> gr v w -> Int) -> PolyGr x y gr

-- Wrapper quantifying an explicitly unmatchable binary relation.
type UnmatchGr :: forall (x :: Type) -> forall (y :: Type) -> (x %Unmatchable -> y %Unmatchable -> Type) -> Type
data UnmatchGr x y gr where
  MkUnmatchGr ::
    forall (x :: Type) (y :: Type) (gr :: x %Unmatchable -> y %Unmatchable -> Type).
    (foreach (v :: x) (w :: y) -> gr v w -> Int) -> UnmatchGr x y gr

runPolyGr ::
  forall (x :: Type) (y :: Type) {m :: Matchability} (gr :: x %m -> y %m -> Type).
  PolyGr x y gr -> foreach (v :: x) (w :: y) -> gr v w -> Int
runPolyGr (MkPolyGr k) v w g = k v w g

runUnmatchGr ::
  forall (x :: Type) (y :: Type) (gr :: x %Unmatchable -> y %Unmatchable -> Type).
  UnmatchGr x y gr -> foreach (v :: x) (w :: y) -> gr v w -> Int
runUnmatchGr (MkUnmatchGr k) v w g = k v w g

-- 1. Matchability-polymorphic gr unified across an existential GADT lambda pattern.
polySomeRel ::
  forall (a :: Type) (x :: Type) (y :: Type) (relF :: x -> y -> a -> Type).
  foreach (v0 :: x) (r0 :: a) ->
  SomeRel a x y relF v0 r0 ->
  (foreach (v :: x) (r :: a) -> forall {w :: y}. relF v w r -> Int) ->
  Int
polySomeRel v0 r0 sr h =
  runPolyGr (MkPolyGr (\v r (MkSomeRel rf) -> h v r rf)) v0 r0 sr

-- 2. Explicitly unmatchable gr unified across an existential GADT lambda pattern.
unmatchSomeRel ::
  forall (a :: Type) (x :: Type) (y :: Type) (relF :: x -> y -> a -> Type).
  foreach (v0 :: x) (r0 :: a) ->
  SomeRel a x y relF v0 r0 ->
  (foreach (v :: x) (r :: a) -> forall {w :: y}. relF v w r -> Int) ->
  Int
unmatchSomeRel v0 r0 sr h =
  runUnmatchGr (MkUnmatchGr (\v r (MkSomeRel rf) -> h v r rf)) v0 r0 sr

-- 3. Retained existential pattern whose body enters a nested existential implication.
polyRetainedThenExist ::
  forall (a :: Type) (x :: Type) (y :: Type) (relH :: x -> y -> a -> Type) (relF :: x -> y -> a -> Type).
  foreach (v0 :: x) (w0 :: y) ->
  RelWithWitness a x y relH v0 w0 ->
  (foreach (v :: x) (r :: a) -> SomeRel a x y relF v r) ->
  (foreach (v :: x) (w :: y) (r :: a) -> forall {w' :: y}. relF v w' r -> relH v w r -> Int) ->
  Int
polyRetainedThenExist v0 w0 rw mkS h =
  runPolyGr (MkPolyGr (\v w (MkRelWithWitness r rh) ->
    case mkS v r of
      MkSomeRel rf -> h v w r rf rh)) v0 w0 rw

-- 4. Genuine constant motive with a pending implication still falls back to inversion.
constWithPendingImplic ::
  forall (a :: Type) (x :: Type) (y :: Type) (relF :: x -> y -> a -> Type).
  foreach (v0 :: x) (r0 :: a) ->
  (foreach (v :: x) (r :: a) -> SomeRel a x y relF v r) ->
  Int
constWithPendingImplic v0 r0 mkS =
  runUnmatchGr (MkUnmatchGr (\v r mx ->
    case mkS v r of
      MkSomeRel _ -> case mx of
        Just n  -> n
        Nothing -> 0)) v0 r0 (Just (42 :: Int))

usePolyGr ::
  forall (x :: Type) (y :: Type) {m :: Matchability} (gr :: x %m -> y %m -> Type).
  PolyGr x y gr -> Int
usePolyGr _ = 7

-- 5. Pure lambda-only inference (no external gr argument at all).
polyOnlySomeRel ::
  forall (a :: Type) (x :: Type) (y :: Type) (relF :: x -> y -> a -> Type).
  (foreach (v :: x) (r :: a) -> forall {w :: y}. relF v w r -> Int) ->
  Int
polyOnlySomeRel h =
  usePolyGr (MkPolyGr (\v r (MkSomeRel rf) -> h v r rf))

polyOnlyRetained ::
  forall (a :: Type) (x :: Type) (y :: Type) (relH :: x -> y -> a -> Type) (relF :: x -> y -> a -> Type).
  (foreach (v :: x) (r :: a) -> SomeRel a x y relF v r) ->
  (foreach (v :: x) (w :: y) (r :: a) -> forall {w' :: y}. relF v w' r -> relH v w r -> Int) ->
  Int
polyOnlyRetained mkS h =
  usePolyGr (MkPolyGr (\v w (MkRelWithWitness r rh) ->
    case mkS v r of
      MkSomeRel rf -> h v w r rf rh))

data Tag (v :: Bool) (w :: Bool) (r :: Bool) where
  MkTag :: Int -> Tag v w r

main :: IO ()
main = do
  let r1 = polySomeRel True False (MkSomeRel @Bool @Bool @Bool @Tag (MkTag @True @True @False 10))
             (\v r (MkTag n) -> (if v then 1 else 0) + (if r then 2 else 0) + n)
      r2 = unmatchSomeRel False True (MkSomeRel @Bool @Bool @Bool @Tag (MkTag @False @True @True 20))
             (\v r (MkTag n) -> (if v then 1 else 0) + (if r then 2 else 0) + n)
      r3 = polyRetainedThenExist True False
             (MkRelWithWitness True (MkTag @True @False @True 30))
             (\_ _ -> MkSomeRel @Bool @Bool @Bool @Tag (MkTag @_ @False 5))
             (\_ _ _ (MkTag a) (MkTag b) -> a + b)
      r4 = constWithPendingImplic True False
             (\_ _ -> MkSomeRel @Bool @Bool @Bool @Tag (MkTag @_ @False 0))
      r5 = polyOnlySomeRel @Bool @Bool @Bool @Tag (\_ _ (MkTag n) -> n)
      r6 = polyOnlyRetained @Bool @Bool @Bool @Tag @Tag
             (\_ _ -> MkSomeRel @Bool @Bool @Bool @Tag (MkTag @_ @False 1))
             (\_ _ _ (MkTag a) (MkTag b) -> a + b)
  print (r1, r2, r3, r4, r5, r6)
