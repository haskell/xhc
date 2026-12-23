{-# LANGUAGE DependentTypes #-}
-- A type uses isRed and isOn, so GHC checks them in an early batch. Their
-- bodies use an explicit and a derived instance of this module.
module NativeTableLocalInstanceType where

import Data.Type.Equality ((:~:) (..))

data Colour = Red | Green

instance Eq Colour where
  Red   == Red   = True
  Green == Green = True
  _     == _     = False

isRed :: Colour -> Bool
isRed Red = True
isRed c   = c == Red

type Answer = isRed 'Green

redIsRed :: isRed 'Red :~: 'True
redIsRed = Refl

data Light = On | Off deriving Eq

isOn :: Light -> Bool
isOn On = True
isOn l  = l == On

type Lit = isOn 'Off

onIsOn :: isOn 'On :~: 'True
onIsOn = Refl
