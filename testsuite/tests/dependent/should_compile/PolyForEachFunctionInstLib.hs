{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ListTuplePuns #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeOperators #-}
{-# OPTIONS_GHC -fwrite-source-equations #-}

module PolyForEachFunctionInstLib
  ( Iso (..)
  , myNot (..)
  , polyId
  , cong2
  ) where

import Data.Type.Equality ((:~:) (Refl))

myNot :: Bool -> Bool
myNot True = False
myNot False = True

polyId :: forall a. foreach (x :: a) -> x :~: x
polyId _ = Refl

cong2
  :: forall a b c (f :: a -> b -> c)
   . foreach (x1 :: a) -> foreach (x2 :: a)
  -> foreach (y1 :: b) -> foreach (y2 :: b)
  -> x1 :~: x2 -> y1 :~: y2 -> f x1 y1 :~: f x2 y2
cong2 _ _ _ _ Refl Refl = Refl

data Iso a b where
  MkIso
    :: foreach (to :: a -> b)
    -> foreach (from :: b -> a)
    -> (foreach (x :: a) -> from (to x) :~: x)
    -> (foreach (y :: b) -> to (from y) :~: y)
    -> Iso a b
