{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module DependentPromotedLiteralsFail where

import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))

polyThree :: forall a. Num a => Proxy (3 :: a)
polyThree = Proxy

badBigInt :: (1267650600228229401496703205376 :: Integer) :~: (1267650600228229401496703205377 :: Integer)
badBigInt = Refl

badDouble :: (2.5 :: Double) :~: (2.6 :: Double)
badDouble = Refl

badPolyNoConstraint = Proxy :: forall a. Proxy (3 :: a)

badPolyInst :: Proxy (4 :: Int)
badPolyInst = polyThree @Int
