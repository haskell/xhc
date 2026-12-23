{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs, MagicHash #-}
module Main where

import GHC.Exts (Int(..), (+#))
import GHC.Size

{-# COINDUCTIVE Stream #-}
data Stream (i :: Size) a = SCons
  { shead :: a
  , stail :: Delayed i (\j -> Stream j a)
  }

type StreamInf a = CoInf (\i -> Stream i a)

{-# TOTAL addInt #-}
addInt :: Int -> Int -> Int
addInt (I# a) (I# b) = I# (a +# b)

{-# TOTAL tailS #-}
tailS :: forall (i :: Size) (j :: Size) a. (j <# i) => Stream i a -> Stream j a
tailS s = force @i @j (stail s)

{-# TOTAL zipWithS #-}
zipWithS :: forall (i :: Size) a b c.
            (a -> b -> c) -> Stream i a -> Stream i b -> Stream i c
zipWithS f xs ys = SCons
  (f (shead xs) (shead ys))
  (delay (\ @j -> zipWithS @j f (tailS @i @j xs) (tailS @i @j ys)))

{-# TOTAL fibs #-}
fibs :: forall (i :: Size). Stream i Int
fibs = SCons (I# 0#) (delay (\ @j ->
         SCons (I# 1#) (delay (\ @k ->
           zipWithS @k addInt (fibs @k) (tailS @j @k (fibs @j))))))

fibsBig :: forall (i :: Size). Stream i Integer
fibsBig = SCons 0 (delay (\ @j ->
            SCons 1 (delay (\ @k ->
              zipWithS @k (+) (fibsBig @k) (tailS @j @k (fibsBig @j))))))

nthInf :: forall a. Int -> StreamInf a -> a
nthInf 0 (CoInf s) = shead (s @Size0)
nthInf n (CoInf s) = nthInf @a (n - 1) (CoInf (\ @i -> tailS @(SizeUp i) @i (s @(SizeUp i))))

main :: IO ()
main = do
  -- Delayed Size0 must be in WHNF and never force its body under seq.
  let d0 :: Delayed Size0 (\j -> Int)
      d0 = delay (\ @j -> error "forced Delayed Size0")
  d0 `seq` putStrLn "seq Delayed Size0 OK"
  -- O(n) sharing check: fib 5000 (Int) and fib 300 (Integer) would hang if
  -- call-by-need sharing in Delayed thunks were lost.
  let fibIntStream :: StreamInf Int
      fibIntStream = CoInf (\ @i -> fibs @i)
      fibBigStream :: StreamInf Integer
      fibBigStream = CoInf (\ @i -> fibsBig @i)
  print (nthInf @Int 0 fibIntStream)
  print (nthInf @Int 1 fibIntStream)
  print (nthInf @Int 10 fibIntStream)
  print (nthInf @Int 5000 fibIntStream)
  print (nthInf @Integer 300 fibBigStream)
