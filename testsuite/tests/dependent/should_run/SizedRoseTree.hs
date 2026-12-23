{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs, RankNTypes #-}
module Main where

import GHC.Size

data Nat = Zero | Succ Nat deriving (Eq, Show)

{-# TOTAL addNat #-}
addNat :: Nat -> Nat -> Nat
addNat Zero n     = n
addNat (Succ m) n = Succ (addNat m n)

{-# TOTAL sumNat #-}
sumNat :: [Nat] -> Nat
sumNat []     = Zero
sumNat (x:xs) = addNat x (sumNat xs)

data Rose (i :: Size) a where
  RNode :: forall (i :: Size) (j :: Size) a. (j <# i) => a -> [Rose j a] -> Rose i a

{-# TOTAL roseMap #-}
roseMap :: forall (i :: Size) a b. (a -> b) -> Rose i a -> Rose i b
roseMap f (RNode @_ @j x ts) = RNode @i @j (f x) (map (roseMap @j f) ts)

{-# TOTAL roseSize #-}
roseSize :: forall (i :: Size) a.
            (forall (k :: Size). Rose k a -> Bool) -> Rose i a -> Nat
roseSize keep (RNode @_ @j _ ts) =
  Succ (sumNat (map (roseSize @j keep) (filter (keep @j) ts)))

roseRoot :: Rose i a -> a
roseRoot (RNode x _) = x

main :: IO ()
main = do
  let leaf :: forall (i :: Size). Int -> Rose (SizeUp i) Int
      leaf x = RNode @(SizeUp i) @i x []
      tree :: Rose (SizeUp (SizeUp Size0)) Int
      tree = RNode @(SizeUp (SizeUp Size0)) @(SizeUp Size0) 1
               [leaf @Size0 2, leaf @Size0 3, leaf @Size0 4]
      mapped = roseMap (* 10) tree
  print (roseRoot mapped)
  print (roseSize (\ _ -> True) mapped)
  print (roseSize (\ t -> roseRoot t >= 30) mapped)
