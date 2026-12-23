{-# LANGUAGE DependentTypes, GADTs, Strict #-}
module Main where

import Data.Kind (Type)

data Tag :: Bool -> Type where
  On :: Tag True
  Off :: Tag False

readTag :: foreach (b :: Bool) -> Tag b -> Bool
readTag b _ = b

ignore :: Bool -> Bool
ignore ~x = readTag ((\ ~_ -> True) x) On

ignoreVar :: Bool -> Bool
ignoreVar ~x = readTag ((\ ~(y) -> True) x) On

carry :: Bool
carry = readTag ((\ ~y -> y) False) Off

main :: IO ()
main = print (ignore (error "wildcard forced input"), ignoreVar (error "variable forced input"), carry)
