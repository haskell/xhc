{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs, MagicHash #-}
module Main where

import GHC.Exts (Int(..), (+#))
import GHC.Size

{-# COINDUCTIVE Stream #-}
data Stream (s :: ExtSize) a = SCons
  { shead :: a
  , stail :: Delayed s (\j -> Stream (Fin j) a)
  }

{-# TOTAL addInt #-}
addInt :: Int -> Int -> Int
addInt (I# a) (I# b) = I# (a +# b)

{-# TOTAL tailS #-}
tailS :: forall (s :: ExtSize) (j :: Size) a. (j <# s) => Stream s a -> Stream (Fin j) a
tailS s = force @s @j (stail s)

-- Coinductive limit introduction via closeCo (exact spec example).
{-# TOTAL tailInf #-}
tailInf :: forall a. Stream Infty a -> Stream Infty a
tailInf s = closeCo @(\t -> Stream t a) (\ @i -> force @Infty @i (stail s))

{-# TOTAL zipWithS #-}
zipWithS :: forall (s :: ExtSize) a b c.
            (a -> b -> c) -> Stream s a -> Stream s b -> Stream s c
zipWithS f xs ys = SCons
  (f (shead xs) (shead ys))
  (delay @s (\ @j -> zipWithS @(Fin j) f (tailS @s @j xs) (tailS @s @j ys)))

{-# TOTAL fibsIntAt #-}
fibsIntAt :: forall (i :: Size). Stream (Fin i) Int
fibsIntAt = SCons (I# 0#) (delay @(Fin i) (\ @j ->
              SCons (I# 1#) (delay @(Fin j) (\ @k ->
                zipWithS @(Fin k) addInt (fibsIntAt @k) (tailS @(Fin j) @k (fibsIntAt @j))))))

{-# TOTAL fibsInt #-}
fibsInt :: Stream Infty Int
fibsInt = closeCo @(\t -> Stream t Int) (\ @i -> fibsIntAt @i)

fibsBigAt :: forall (i :: Size). Stream (Fin i) Integer
fibsBigAt = SCons 0 (delay @(Fin i) (\ @j ->
              SCons 1 (delay @(Fin j) (\ @k ->
                zipWithS @(Fin k) (+) (fibsBigAt @k) (tailS @(Fin j) @k (fibsBigAt @j))))))

fibsBig :: Stream Infty Integer
fibsBig = closeCo @(\t -> Stream t Integer) (\ @i -> fibsBigAt @i)

-- Phase 2a + Phase 3 implicit narrowing: Stream Infty a -> Stream (Fin i) a.
{-# TOTAL narrowStream #-}
narrowStream :: forall (i :: Size) a. Stream Infty a -> Stream (Fin i) a
narrowStream s = s

{-# TOTAL zipWithFromInf #-}
zipWithFromInf :: forall (i :: Size) a b c.
                  (a -> b -> c) -> Stream Infty a -> Stream Infty b -> Stream (Fin i) c
zipWithFromInf f xs ys = zipWithS @(Fin i) f xs ys

-- First-class predicative Stream Infty in ordinary containers (no CoInf needed).
streamList :: [Stream Infty Int]
streamList = [fibsInt, tailInf fibsInt]

nthInf :: forall a. Int -> Stream Infty a -> a
nthInf 0 s = shead s
nthInf n s = nthInf @a (n - 1) (tailInf s)

main :: IO ()
main = do
  -- Delayed (Fin Size0) must be in WHNF and never force its body under seq.
  let d0 :: Delayed (Fin Size0) (\j -> Int)
      d0 = delay @(Fin Size0) (\ @j -> error "forced Delayed (Fin Size0)")
  d0 `seq` putStrLn "seq Delayed (Fin Size0) OK"
  -- Implicit narrowing and predicative container check.
  let s_sum :: Stream (Fin Size0) Int
      s_sum = zipWithFromInf @Size0 addInt fibsInt (tailInf fibsInt)
  print (shead s_sum)
  print (map shead streamList)
  -- O(n) sharing check at ExtSize Infty: fib 5000 (Int) and fib 300 (Integer).
  print (nthInf @Int 0 fibsInt)
  print (nthInf @Int 1 fibsInt)
  print (nthInf @Int 10 fibsInt)
  print (nthInf @Int 5000 fibsInt)
  print (nthInf @Integer 300 fibsBig)
