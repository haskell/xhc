{-# LANGUAGE DataKinds, GADTs, ListTuplePuns, TypeOperators #-}
module Main where

import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))
import LogicalRetainedEnumProvider

main :: IO ()
main = do
  print (tag Red :: Proxy 'Red, forward Green :: Proxy 'Green)
  print (tagMaybe Nothing :: Proxy ('Nothing :: Maybe Bool),
         tagMaybe (Just True) :: Proxy ('Just 'True), present False :: Proxy ('Just 'False))
  print (tagNat (Succ Zero) :: Proxy ('Succ 'Zero),
         forwardSucc (Succ Zero) :: Proxy ('Succ ('Succ 'Zero)))
  print (tagList [] :: Proxy ('[] :: [[Nat]]),
         tagList [[Succ Zero], []] :: Proxy '[ '[ 'Succ 'Zero], '[]],
         tagList ([Succ Zero] : []) :: Proxy '[ '[ 'Succ 'Zero]])
  case (plusZero (Succ (Succ Zero)), plusZeroRows (Succ (Succ Zero))) of
    (Refl, Refl) -> putStrLn "right identity"
