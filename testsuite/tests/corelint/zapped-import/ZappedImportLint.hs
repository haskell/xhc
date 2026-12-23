module Main (main, consumer) where

import ZapProvider (Recurse, provider)

{-# NOINLINE consumer #-}
consumer :: Recurse [Int]
consumer = provider ()

main :: IO ()
main = print consumer
