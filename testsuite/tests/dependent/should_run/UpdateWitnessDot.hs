{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE OverloadedRecordDot #-}
module Main where

data Reading (active :: Bool) = Reading Int

data Sensor = Sensor
  { active :: Bool
  , reading :: Reading active
  }

preserveSel :: Sensor -> Sensor
preserveSel s = s { active = active s }

preserveDot :: Sensor -> Sensor
preserveDot s = s { active = s.active }

replace :: Sensor -> Sensor
replace s = s { active = False, reading = Reading 23 }

observe :: Sensor -> (Bool, Int)
observe (Sensor status (Reading n)) = (status, n)

main :: IO ()
main = do
  let sensor = Sensor True (Reading 7)
  print (observe (preserveSel sensor))
  print (observe (preserveDot sensor))
  print (observe (replace sensor))
