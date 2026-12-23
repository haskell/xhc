{-# LANGUAGE DependentTypes, TypeFamilies #-}
module Main where

import Data.Kind (Type)
import GHC.Tuple (Unit)

type FT :: Bool -> Type
type family FT b where
  FT True = Unit
  FT False = Int

tT :: Bool -> Type
tT True = Unit
tT False = Int

describe :: foreach (a :: Type) -> String
describe a = case a of
  Int -> "int"
  Unit -> "unit"
  _ -> "other"

-- The TypeRep of a reducible family application is that of its reduct.
main :: IO Unit
main = do
  putStrLn (describe (FT False))
  putStrLn (describe (type (FT True)))
  putStrLn (describe (type (tT False)))
