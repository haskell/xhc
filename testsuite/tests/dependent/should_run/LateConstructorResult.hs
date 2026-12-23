{-# LANGUAGE DependentTypes #-}
module Main (main) where

import Data.Proxy (Proxy(..))
import LateConstructorResultTypes

values :: Vec n a -> [a]
values Empty = []
values (Extend x xs) = x : values xs

unbox :: VectorBox a -> (Int, [a])
unbox (VectorBox n @element xs) = (natValue n, values xs :: [element])

readTagged :: TaggedPayload a -> (Int, String, a)
readTagged (TaggedPayload n payload tag x) = (n, show tag, x :: payload)

readIndex :: KindBox Bool True -> (Int, Proxy True)
readIndex (KindBox n index p) = (natValue n, p :: Proxy index)

readIndexedPayload :: IndexedPayload n a -> (Int, a)
readIndexedPayload (IndexedPayload n @element payload) = (natValue n, payload :: element)

main :: IO ()
main = do
  print (unbox (VectorBox (S (S Z)) @Bool (Extend True (Extend False Empty))))
  print (readTagged (TaggedPayload 1 Int 's' (7 :: Int)))
  print (readIndex (KindBox Z True Proxy))
  print (readIndexedPayload (IndexedPayload (S Z) True))
