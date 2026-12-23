module Provider (observe) where

observe :: Bool -> Bool -> Bool
observe False b = b
observe True _ = True
