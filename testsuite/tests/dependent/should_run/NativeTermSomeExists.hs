{-# LANGUAGE DependentTypes #-}
module Main where

import Control.Applicative (many, some)
import Data.Kind (Type)
import Data.Proxy (Proxy)
import GHC.Tuple (Unit)
import GHC.Types (List)

data Nat = Zero | Succ Nat

-- exists and some are ordinary variables in term syntax.
exists :: Int -> Bool
exists n = n > 0

witness :: forall (t :: Type) -> List Char
witness _ = "type"

-- In type syntax they are keywords.
type Packed = exists (n :: Nat). Proxy n

main :: IO Unit
main = do
  print (some Nothing :: Maybe (List Int))
  print (many Nothing :: Maybe (List Int))
  print (exists 3)
  putStrLn (witness Packed)
  putStrLn (witness (type (some (n :: Nat) | Proxy n)))
