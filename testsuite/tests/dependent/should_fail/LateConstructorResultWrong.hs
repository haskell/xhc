{-# LANGUAGE DependentTypes #-}
module LateConstructorResultWrong where

import LateConstructorResultTypes

wrong :: TaggedPayload Bool
wrong = TaggedPayload 1 Int 's' (7 :: Int)
