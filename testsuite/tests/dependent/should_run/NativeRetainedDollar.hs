{-# LANGUAGE DataKinds, DependentTypes, GADTs, LinearTypes, RankNTypes #-}
{-# LANGUAGE TypeAbstractions, TypeApplications #-}
module Main where

import Data.Proxy (Proxy (..))
import NativeRetainedDollarLib

result :: Retained P
result = construct $ \ @a b _ _ -> case b of
  True -> Proxy
  False -> error "wrong retained callback input"

rawResult :: Retained P
rawResult = MkRetained True $ \ @a b _ _ -> case b of
  True -> Proxy
  False -> error "wrong retained callback input"

directResult :: Retained P
directResult = MkRetained True (\ @a b _ _ -> case b of
  True -> Proxy
  False -> error "wrong retained callback input")

linearDirect :: Bool %1 -> Retained P
linearDirect count = MkRetained True (\ @a _ _ _ -> case count of
  True -> Proxy
  False -> Proxy)

observe :: Retained P -> Bool
observe value = case value of
  MkRetained True check -> case check @Bool True Proxy Proxy of
    Proxy -> True
  MkRetained False _ -> False

main :: IO ()
main = print (observe result && observe rawResult && observe directResult)
