{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
module Main where

import NativeForEachQuantConstraintLib

clientForward :: foreach (n :: Nat) -> (forall a. Eq a => Eq (Vec n a)) => Vec n Int -> Vec n Int -> Bool
clientForward n v1 v2 = eqVec n v1 v2 && checkQCBox (MkQCBox n v1 v2)

main :: IO ()
main = do
  let v0  = VNil :: Vec 'Z Int
      v1a = VCons (1 :: Int) VNil
      v1b = VCons (1 :: Int) VNil
      v1c = VCons (2 :: Int) VNil
      c1a = VCons 'a' VNil
      c1b = VCons 'a' VNil
  print (eqVec Z v0 v0)
  print (eqVec (S Z) v1a v1b, eqVec (S Z) v1a v1c)
  print (forwardEqVec (S Z) v1a v1b, forwardEqVec (S Z) v1a v1c)
  print (eqVecFromOrd (S Z) v1a v1b, eqVecFromOrd (S Z) v1a v1c)
  print (nestedForeachQC Z (S Z) v0 v0 c1a c1b)
  print (matchNatQC Z v0, matchNatQC (S Z) v1a)
  print (checkQCBox (MkQCBox Z v0 v0), checkQCBox (packQCBox (S Z) v1a v1c))
  print (clientForward (S Z) v1a v1b, clientForward (S Z) v1a v1c)
