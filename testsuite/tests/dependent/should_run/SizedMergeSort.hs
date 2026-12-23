{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs #-}
module Main where

import GHC.Size

data SList (i :: Size) a where
  SNil  :: forall (i :: Size) a. SList i a
  SCons :: forall (i :: Size) (j :: Size) a. (j <# i) => a -> SList j a -> SList i a

{-# TOTAL split #-}
split :: forall (i :: Size) a. SList i a -> (SList i a, SList i a)
split SNil = (SNil, SNil)
split (SCons @_ @j x SNil) = (SCons @i @j x SNil, SNil)
split (SCons @_ @j x (SCons @_ @k y xs)) =
  let (l, r) = split @k xs
  in (SCons @i @k x l, SCons @i @k y r)

{-# TOTAL merge #-}
merge :: Ord a => [a] -> [a] -> [a]
merge [] ys = ys
merge xs [] = xs
merge (x:xs) (y:ys)
  | x <= y    = x : merge xs (y:ys)
  | otherwise = y : merge (x:xs) ys

{-# TOTAL mergeSort #-}
mergeSort :: forall (i :: Size) a. Ord a => SList i a -> [a]
mergeSort SNil           = []
mergeSort (SCons x SNil) = [x]
mergeSort (SCons @_ @j x (SCons @_ @k y xs)) =
  let (l, r) = split @k xs
  in merge (mergeSort @j (SCons @j @k x l))
           (mergeSort @j (SCons @j @k y r))

data SomeSList a where
  SomeSList :: forall (i :: Size) a. SList i a -> SomeSList a

toSized :: [a] -> SomeSList a
toSized []     = SomeSList @Size0 SNil
toSized (x:xs) = case toSized xs of
  SomeSList @j ys -> SomeSList @(SizeUp j) (SCons @(SizeUp j) @j x ys)

main :: IO ()
main = do
  let runSort xs = case toSized xs of SomeSList @i sxs -> mergeSort @i sxs
  print (runSort ([] :: [Int]))
  print (runSort ([42] :: [Int]))
  print (runSort ([5, 2, 8, 1, 9, 3, 7, 4, 6] :: [Int]))
