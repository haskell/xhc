{-# LANGUAGE DependentTypes, TypeFamilies #-}
module Main (main) where

import Data.Type.Equality ((:~:)(Refl))
import RetainedResultTransportTypes

type family UnAt (a :: At (S (S Z)) i) :: Bool where
  UnAt ('At (S (S Z)) i) = True

promoted :: UnAt ('At (S (S Z)) (FZ @(S Z))) :~: True
promoted = Refl

main :: IO ()
main =
  case promoted of
    Refl -> do
      print (fst (readAt (At (S (S Z)) (type (FZ @(S Z))))))
      print (fst (readAt (At (S Z) (type (FZ @Z)))))
