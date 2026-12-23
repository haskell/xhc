{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RebindableSyntax #-}
module Main where

import GHC.TypeLits (Symbol)
import Prelude

data Reading (active :: Bool) = Reading Int

data Sensor = Sensor
  { active :: Bool
  , reading :: Reading active
  }

getField :: forall (label :: Symbol) r. r -> Bool
getField _ = False

check :: Sensor -> (Bool, Bool, Bool)
check s = (getField @"active" s, s.virtual, s.active)

main :: IO ()
main = print (check (Sensor True (Reading 7)))
