{-# LANGUAGE CPP, DataKinds, DependentTypes, LogicalTypes, GADTs, ScopedTypeVariables, TypeApplications #-}
module Main (main) where

import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (unless)
import Data.List (isInfixOf)
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L)
import Sample.Rows (Join, Length(..), Row(..))
import Sample.WholeTransport (rightIdentity, transport)

{-# NOINLINE relay #-}
relay :: forall (n %L :: Length) a. Row (Join n 'Start) a -> Row n a
relay = transport @n @a

#ifdef PARTIAL_INDEX
{-# NOINLINE index #-}
index :: Length
index = error "retained index demanded"

retained :: Bool
retained = case rightIdentity index of Refl -> True
#else
retained :: Bool
retained = case rightIdentity (Next Start) of Refl -> True
#endif

main :: IO ()
main = do
  proof <- evaluate retained
  let delayed = relay @('Next 'Start) @Int (error "row payload demanded")
      withTail = relay @('Next 'Start) @Int (Cell 27 (error "row tail demanded"))
  ignored <- evaluate (const (17 :: Int) delayed)
  first <- evaluate (case withTail of Cell value _ -> value)
  payload <- try @SomeException (evaluate delayed)
  tailResult <- try @SomeException (evaluate (case withTail of Cell _ rest -> rest))
  let says msg = either (isInfixOf msg . displayException) (const False)
  unless (proof && ignored == 17 && first == 27 && says "row payload demanded" payload
          && says "row tail demanded" tailResult) $
    fail "native transport changed the row's demand behavior"
  print (proof, ignored, first, True, True)
