-- Roadmap card existential-quantification: exists a. Show a /\ a opened with withEvidence, Pack @Int with the | form, and implicit opening of a plain exists.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.Exists
import GHC.Tuple (Tuple2)

mk :: Bool -> exists a. Show a /\ a
mk True = (1 :: Int)
mk False = "s"

packed :: exists a | Tuple2 a (a -> String)
packed = Pack @Int (42, show)

open :: (exists a | Tuple2 a (a -> String)) -> String
open (Pack @a (y, r)) = r (y :: a)

mkList :: Bool -> exists a. List a
mkList True = [1 :: Int, 2]
mkList False = "abc"

main :: IO Unit
main = do
  putStrLn (withEvidence (mk True) show)
  putStrLn (open packed)
  print (length (mkList True))
