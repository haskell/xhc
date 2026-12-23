{-# LANGUAGE DependentTypes, BangPatterns #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Proxy (Proxy (Proxy))
import GHC.Tuple (Unit)
import GHC.Types (List)

data Nat = Zero | Succ Nat
  deriving Show

data DBox where
  MkD :: foreach (n :: Nat) -> Proxy n -> DBox

data LBox where
  MkL :: foreach (xs :: List Bool) -> Proxy xs -> LBox

-- Wrappers around a constructor pattern in a retained field.
isPos :: DBox -> Bool
isPos (MkD !(Succ _) _) = True
isPos _ = False

annotated :: DBox -> Bool
annotated (MkD (Succ _ :: Nat) _) = True
annotated _ = False

aliasInSig :: DBox -> Nat
aliasInSig (MkD (m@(Succ _) :: Nat) _) = m
aliasInSig _ = Zero

aliasInBang :: DBox -> Nat
aliasInBang (MkD !(m@(Succ _)) _) = m
aliasInBang _ = Zero

atLeastTwo :: DBox -> Bool
atLeastTwo (MkD (Succ !(Succ _)) _) = True
atLeastTwo _ = False

single :: LBox -> Bool
single (MkL (True : ![]) _) = True
single _ = False

-- A bang on a variable field pattern still forces the field.
forced :: DBox -> Bool
forced (MkD !_ _) = True

main :: IO Unit
main = do
  let one = Succ Zero
      two = Succ one
      bottom = errorWithoutStackTrace "forced" :: Nat
  print (isPos (MkD one Proxy), isPos (MkD Zero Proxy))
  print (annotated (MkD one Proxy), annotated (MkD Zero Proxy))
  print (aliasInSig (MkD two Proxy), aliasInBang (MkD one Proxy))
  print (atLeastTwo (MkD two Proxy), atLeastTwo (MkD one Proxy))
  print (single (MkL [True] Proxy), single (MkL [True, False] Proxy))
  r <- try (evaluate (forced (MkD bottom Proxy)))
  putStrLn (either (\e -> show (e :: ErrorCall)) show r)
