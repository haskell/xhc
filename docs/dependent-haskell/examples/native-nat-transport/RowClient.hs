{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, GADTs, ScopedTypeVariables, TypeApplications #-}
module Main (main) where

import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (unless)
import Data.List (isInfixOf)
import GHC.TerminationMode (L)
import Sample.Rows (Join, Length(..), Row(..))
import Sample.Transport (retag)

{-# NOINLINE relay #-}
relay :: forall (n %L :: Length) a. Row (Join n 'Start) a -> Row n a
relay = retag @n @a

main :: IO ()
main = do
  let delayed = relay @('Next 'Start) @Int (error "row payload demanded")
      withTail = relay @('Next 'Start) @Int (Cell 27 (error "row tail demanded"))
  ignored <- evaluate (const (17 :: Int) delayed)
  first <- evaluate (case withTail of Cell value _ -> value)
  payload <- try @SomeException (evaluate delayed)
  tailResult <- try @SomeException (evaluate (case withTail of Cell _ rest -> rest))
  let says msg = either (isInfixOf msg . displayException) (const False)
  unless (ignored == 17 && first == 27 && says "row payload demanded" payload
          && says "row tail demanded" tailResult) $
    fail "native transport changed the row's demand behavior"
  print (ignored, first, True, True)
