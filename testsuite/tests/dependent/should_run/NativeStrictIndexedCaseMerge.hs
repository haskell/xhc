{-# LANGUAGE DependentTypes, Strict, NoStrictData #-}
module Main where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

type Shell :: Nat -> Type
data Shell n where
  Box :: Bool -> Shell (Succ n)
  End :: Shell (Succ n)

keep :: foreach (n :: Nat) (s :: Shell (Succ n)) -> Bool
keep _ _ = True

written :: foreach (n :: Nat) (s :: Shell (Succ n)) -> Bool
written n s = case s of
  Box flag -> case flag of
    True -> keep n s
    False -> False
  End -> True

main :: IO ()
main = do
  let yes, no :: Shell (Succ Zero)
      ~yes = Box True
      ~no = Box False
  print (written Zero yes, written Zero no, written Zero End)
