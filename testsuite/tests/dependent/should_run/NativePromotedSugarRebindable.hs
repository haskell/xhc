{-# LANGUAGE DependentTypes, RebindableSyntax #-}
module Main (main) where

import Data.Type.Equality ((:~:)(Refl))
import Prelude (Bool(..), IO, print)

data Flag = ChooseFirst | ChooseSecond

ifThenElse :: Flag -> a -> a -> a
ifThenElse ChooseFirst  yes _ = yes
ifThenElse ChooseSecond _ no  = no

proof :: (if ChooseSecond then False else True) :~: True
proof = Refl

main :: IO ()
main = case proof of
  Refl -> print (if ChooseSecond then False else True)
