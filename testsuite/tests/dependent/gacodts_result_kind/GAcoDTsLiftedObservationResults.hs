{-# LANGUAGE DataKinds, GAcoDTs, GADTs, MagicHash #-}
{-# LANGUAGE PolyKinds, RankNTypes, StrictData #-}
module GAcoDTsLiftedObservationResults where

import Data.Proxy (Proxy(..))
import GHC.Exts (Int(I#), Int#)

data N = Z | S N

data C (n :: N) where
  apply :: C ('S n) -> Int -> Int#
  poly :: C 'Z -> (forall k (p :: k). Proxy p -> Proxy p)

make :: Int -> C n
apply (make _) = \(I# x) -> x
poly (make _) = \p -> p

data Box where
  Box :: (Int -> Int#) -> Box
  unBox :: Box -> Int -> Int#

makeBox :: () -> Box
unBox (makeBox _) = \(I# x) -> x

value :: (Int, Int, Proxy 'True)
value = (I# (apply (make 3 :: C ('S 'Z)) 7), I# (unBox (makeBox ()) 6),
         poly (make 3 :: C 'Z) Proxy)
