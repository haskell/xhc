{-# LANGUAGE DependentTypes #-}
module NativeSeqResultIndexData (Ix (Token)) where

data Ix (b :: Bool) = Token Bool
