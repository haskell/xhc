{-# LANGUAGE LogicalTypes, MagicHash, ScopedTypeVariables #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.List (isPrefixOf)
import Data.Sequence.Internal (Digit(..), Elem(..), FingerTree(..), Node(..), Seq(Seq))
import GHC.Exts (Int(I#))
import GHC.TerminationMode (L)
import LogicalContainerValidators (validateBits)
import LogicalNewtypeFieldProvider (Box(..), report, SequenceBox(..), reportSequence)

validate :: Box -> (Box %L -> Bool) -> Bool
validate value done = case value of
  Empty -> done Empty
  Box (Elem bits) -> validateBits bits (\finite -> done (Box (Elem finite)))

samePayload :: Box %L -> Bool
samePayload value = case value of
  Box (Elem [True, False]) -> True
  _ -> False

main :: IO ()
main = do
  let finite = Box (Elem [True, False])
  print (report (Box (Elem ((:) True []))), validate finite report, validate finite samePayload,
         const True (validate (error "unused validation") report))
  print (reportSequence (SequenceBox (Seq
    (Deep (I# 4#) (One (Elem ((:) True [])))
      (Single (Node2 (I# 2#) (Elem []) (Elem ((:) False []))))
      (One (Elem ((:) True ((:) False []))))))))
  result <- try (evaluate (validate (Box (Elem [True, error "nested Elem payload"])) report))
  case result of
    Left (err :: ErrorCall) | "nested Elem payload" `isPrefixOf` show err -> pure ()
    _ -> fail "the nested field must be evaluated before the erased use"
