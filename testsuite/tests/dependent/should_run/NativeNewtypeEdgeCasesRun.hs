{-# LANGUAGE BangPatterns, DataKinds, DependentTypes, GADTs, PolyKinds, ScopedTypeVariables, TypeOperators #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Type.Equality ((:~:)(..))

data Nat = Z | S Nat deriving (Show)

natToInt :: Nat -> Int
natToInt Z     = 0
natToInt (S n) = 1 + natToInt n

newtype Wrap = MkWrap Nat
newtype Wrap2 = MkWrap2 Nat
newtype OuterW = MkOuterW Wrap2

data Proxy' (x :: k) = MkProxy'

-- 1. Inner AsPat under banged and constructor-refining newtype patterns (Blocker 3).
asBangVar :: foreach (w :: Wrap) -> Proxy' w -> (Int, Int)
asBangVar !(MkWrap a@n) MkProxy' = (natToInt a, natToInt n)

asBangWild :: foreach (w :: Wrap) -> Proxy' w -> Nat
asBangWild !(MkWrap a@_) MkProxy' = a

asBangRefined :: foreach (w :: Wrap) -> (forall (n :: Nat). w :~: MkWrap n -> Nat -> Int) -> Int
asBangRefined !(MkWrap a@n) k = k Refl a + natToInt n

asBangWildRefined :: foreach (w :: Wrap) -> (forall (n :: Nat). w :~: MkWrap n -> Nat -> Int) -> Int
asBangWildRefined !(MkWrap a@_) k = k Refl a

asInnerBang :: foreach (w :: Wrap) -> (forall (n :: Nat). w :~: MkWrap n -> Nat -> Int) -> Int
asInnerBang (MkWrap a@(!n)) k = k Refl a + natToInt n

asInnerCon :: foreach (w :: Wrap) -> Proxy' w -> (Int, Int)
asInnerCon (MkWrap Z)       MkProxy' = (0, 0)
asInnerCon (MkWrap a@(S k)) MkProxy' = (natToInt a, natToInt k)

asNestedNewtype :: foreach (w :: OuterW) -> Proxy' w -> Int
asNestedNewtype (MkOuterW a@(MkWrap2 Z))     MkProxy' = case a of MkWrap2 n -> natToInt n
asNestedNewtype (MkOuterW a@(MkWrap2 (S _))) MkProxy' = case a of MkWrap2 n -> natToInt n + 10

-- 2. Irrefutable lazy newtype patterns ~(MkWrap x), w@(~(MkWrap x)), ~(a@(MkWrap x)) (Blocker 4).
lazyTilde :: foreach (w :: Wrap) -> Proxy' w -> (Nat, Proxy' w)
lazyTilde ~(MkWrap x) p = (x, p)

lazyOuterAs :: foreach (w :: Wrap) -> Proxy' w -> (Nat, Proxy' w)
lazyOuterAs w@(~(MkWrap x)) p = (x, p)

lazyInnerAs :: foreach (w :: Wrap) -> Proxy' w -> (Wrap, Nat, Proxy' w)
lazyInnerAs ~(a@(MkWrap x)) p = (a, x, p)

checkLazy :: foreach (wBot :: Wrap) -> Proxy' wBot -> IO ()
checkLazy wBot pBot = do
  -- Matching ~(MkWrap x), w@(~(MkWrap x)), or ~(a@(MkWrap x)) must NOT force wBot.
  let (x1, MkProxy') = lazyTilde wBot pBot
      (x2, MkProxy') = lazyOuterAs wBot pBot
      (_, x3, MkProxy') = lazyInnerAs wBot pBot
  putStrLn "lazy-ok"
  r1 <- try (evaluate x1) :: IO (Either ErrorCall Nat)
  r2 <- try (evaluate x2) :: IO (Either ErrorCall Nat)
  r3 <- try (evaluate x3) :: IO (Either ErrorCall Nat)
  print (either (const True) (const False) r1,
         either (const True) (const False) r2,
         either (const True) (const False) r3)

main :: IO ()
main = do
  let w0 = MkWrap Z
      w2 = MkWrap (S (S Z))
      ow0 = MkOuterW (MkWrap2 Z)
      ow2 = MkOuterW (MkWrap2 (S (S Z)))
      useRef :: forall (w :: Wrap) (n :: Nat). w :~: MkWrap n -> Nat -> Int
      useRef Refl n = natToInt n
  print (asBangVar w2 MkProxy')
  print (natToInt (asBangWild w2 MkProxy'))
  print (asBangRefined w2 useRef, asBangWildRefined w2 useRef, asInnerBang w2 useRef)
  print (asInnerCon w0 MkProxy', asInnerCon w2 MkProxy')
  print (asNestedNewtype ow0 MkProxy', asNestedNewtype ow2 MkProxy')
  let (lx1, MkProxy') = lazyTilde w2 MkProxy'
      (lx2, MkProxy') = lazyOuterAs w2 MkProxy'
      (MkWrap lx3a, lx3b, MkProxy') = lazyInnerAs w2 MkProxy'
  print (natToInt lx1, natToInt lx2, natToInt lx3a, natToInt lx3b)
  let wBot = error "lazy tilde should not force" :: Wrap
  checkLazy wBot MkProxy'
