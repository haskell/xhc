{-# LANGUAGE CPP, DataKinds, DependentTypes, LogicalTypes, GADTs, RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables, TypeApplications, TypeOperators #-}
module Main (main) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L)
import Sample.CallbackProof (withProof)
import Sample.FiberTransport (transport)
import Sample.Rows (Join, Length(..), Row(..))

{-# NOINLINE rightIdentity #-}
rightIdentity :: forall (n %L :: Length). Join n 'Start :~: n
rightIdentity = transport @n @((:~:) (Join n 'Start)) Refl

{-# NOINLINE relay #-}
relay :: forall (n %L :: Length) a. Row (Join n 'Start) a -> Row n a
relay = withProof @n rightIdentity

{-# NOINLINE partialProof #-}
partialProof :: forall (n %L :: Length). Join n 'Start :~: n
partialProof = error "proof demanded"

#ifdef PROGRAMMATIC_CALLBACK
refused :: (forall (m :: Length). Join m 'Start :~: m) ->
           Row ('Next 'Start) Int -> Row ('Next 'Start) Int
refused proof row = withProof @('Next 'Start) proof row
#endif

main :: IO ()
main = do
  first <- case relay @('Next 'Start) (Cell (42 :: Int) (error "row tail demanded")) of
    Cell value rest -> do
      headValue <- evaluate value
      expectError "row tail demanded" (evaluate rest)
      pure headValue
  expectError "proof demanded" (evaluate (withProof @'Start partialProof (End :: Row 'Start Int)))
  print (first, True)
  where
    expectError message action = do
      outcome <- try @ErrorCall action
      case outcome of
        Left err | takeWhile (/= '\n') (displayException err) == message -> pure ()
        _ -> fail ("expected " ++ message)
