-- Roadmap card dependent-haskell: the card example `index :: foreach (xs :: List a) -> Fin (length xs) -> a`, with a static and a run-time list.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import Prelude hiding (length)
import qualified Prelude as P
import System.Environment (getArgs)

data Nat = Z | S Nat

length :: List a -> Nat
length [] = Z
length (_ : xs) = S (length xs)

data Fin :: Nat -> Type where
  FZ :: Fin (S n)
  FS :: Fin n -> Fin (S n)

index :: foreach (xs :: List a) -> Fin (length xs) -> a
index (x : xs) FZ = x
index (x : xs) (FS i) = index xs i

-- The caller checks the bound at run time.
toFin :: foreach (n :: Nat) -> Int -> Maybe (Fin n)
toFin Z _ = Nothing
toFin (S m) k = if k == 0 then Just FZ else fmap FS (toFin m (k - 1))

safeIndex :: List a -> Int -> Maybe a
safeIndex xs k = case toFin (length xs) k of
  Nothing -> Nothing
  Just i -> Just (index xs i)

main :: IO Unit
main = do
  print (index [10, 20, 30 :: Int] (FS (FS FZ)))
  args <- getArgs
  let xs = "abc" ++ concat args
  print (safeIndex xs 1)
  print (safeIndex xs (P.length xs))
