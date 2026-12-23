{-# LANGUAGE DependentTypes #-}

module Main where

import Data.Proxy (Proxy(..))
import UnpackRetainedTelescopeProvider

before :: Before -> Int
before (Before _ payload @a x) = observe payload + x

after :: After -> Int
after (After _ @a payload) = observe payload

main :: IO ()
main = do
  print (before (Before Off (Wrapped (Payload Proxy Proxy 20)) @Int 22))
  let b :: Flag
      b = error "retained field forced"
  print (after (After b @Int (Wrapped (Payload Proxy Proxy 43))))
