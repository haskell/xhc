{-# LANGUAGE DependentTypes #-}

module DependentClassOpInline (runClient) where

import DependentClassOpInlineProv

runClient :: Int -> Int -> Int
runClient x d = stepTwice (WrapBox (IdBox x)) d
