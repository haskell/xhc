{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs, MagicHash #-}
module Main where

import GHC.Exts (Int(..), (+#))
import GHC.Size

{-# COINDUCTIVE Stream #-}
data Stream (i :: Size) a = SCons
  { shead :: a
  , stail :: Delayed i (\j -> Stream j a)
  }

{-# COINDUCTIVE StepStream #-}
data StepStream (i :: Size) a
  = Emit a (Delayed i (\j -> StepStream j a))
  | Skip   (Delayed i (\j -> StepStream j a))

{-# TOTAL addInt #-}
addInt :: Int -> Int -> Int
addInt (I# a) (I# b) = I# (a +# b)

{-# TOTAL natsFrom #-}
natsFrom :: forall (i :: Size). Int -> Stream i Int
natsFrom n = SCons n (delay (\ @j -> natsFrom @j (addInt n (I# 1#))))

{-# TOTAL tailS #-}
tailS :: forall (i :: Size) (j :: Size) a. (j <# i) => Stream i a -> Stream j a
tailS s = force @i @j (stail s)

{-# TOTAL filterStep #-}
filterStep :: forall (i :: Size) a. (a -> Bool) -> Stream i a -> StepStream i a
filterStep p s
  | p (shead s) = Emit (shead s) (delay (\ @j -> filterStep @j p (tailS @i @j s)))
  | otherwise   = Skip           (delay (\ @j -> filterStep @j p (tailS @i @j s)))

type StepInf a = CoInf (\i -> StepStream i a)

takeSteps :: forall a. Int -> StepInf a -> [Maybe a]
takeSteps 0 _ = []
takeSteps n (CoInf s) = case s @Size0 of
  Emit x _ -> Just x : takeSteps @a (n - 1) (CoInf (\ @i -> stepTail @(SizeUp i) @i (s @(SizeUp i))))
  Skip _   -> Nothing : takeSteps @a (n - 1) (CoInf (\ @i -> stepTail @(SizeUp i) @i (s @(SizeUp i))))
  where
    stepTail :: forall (i :: Size) (j :: Size). (j <# i) => StepStream i a -> StepStream j a
    stepTail (Emit _ d) = force @i @j d
    stepTail (Skip d)   = force @i @j d

main :: IO ()
main = do
  let filtered :: StepInf Int
      filtered = CoInf (\ @i -> filterStep @i even (natsFrom @i 0))
  print (takeSteps @Int 6 filtered)
