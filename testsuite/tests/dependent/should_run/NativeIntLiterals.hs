{-# LANGUAGE DependentTypes, NegativeLiterals #-}
module Main where

import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)

-- GHC Proposal #378 (section 4.9), ex7 verbatim.
data X (a :: Int) (b :: Int) = X

data T where
  MkT :: forall (a :: Int) -> foreach (b :: Int) -> X a b -> T

ex7 :: T -> Int
ex7 (MkT a b x) = b

-- Int numerals in retained calls.
fi :: foreach (n :: Int) -> Proxy n -> Int
fi n _ = n * 10

-- Equal Int numerals are equal types.
three :: (3 :: Int) :~: 3
three = Refl

-- A negative literal, in a type and as a retained argument.
negOne :: Proxy (-1 :: Int) -> Int
negOne p = fi (-1) p

main :: IO Unit
main = do
  print (ex7 (MkT 1 2 X))
  print (ex7 (MkT 0 (- 5) X))
  print (fi 3 (Proxy :: Proxy (3 :: Int)))
  print (negOne Proxy)
  case three of
    Refl -> putStrLn "three"
