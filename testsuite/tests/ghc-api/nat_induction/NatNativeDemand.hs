{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, GADTs, ScopedTypeVariables, TypeApplications #-}
module Main (main) where

import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (unless)
import Data.List (isInfixOf)
import GHC.TerminationMode (L)
import NativeNatProvider (transport)
import NativeNatSchema (Append, Cells(..), Count(..))

{-# NOINLINE forward #-}
forward :: forall (n %L :: Count) a. Cells (Append n 'Empty) a -> Cells n a
forward = transport @n @a

main :: IO ()
main = do
  let delayed = forward @('More 'Empty) @Int (error "payload demanded")
      withTail = forward @('More 'Empty) @Int (Layer 42 (error "tail demanded"))
  ignored <- evaluate (const (17 :: Int) delayed)
  headValue <- evaluate (case withTail of Layer n _ -> n)
  payloadError <- try @SomeException (evaluate delayed)
  tailError <- try @SomeException (evaluate (case withTail of Layer _ rest -> rest))
  let says expected = either (isInfixOf expected . displayException) (const False)
  unless (ignored == 17 && headValue == 42
          && says "payload demanded" payloadError && says "tail demanded" tailError) $
    fail "native declaration changed payload demand"
  print (ignored, headValue, True, True)
