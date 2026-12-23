{-# LANGUAGE DependentTypes #-}
module Main (main) where

import Control.Exception (ErrorCall, evaluate, try)
import GHC.TypeNats (Nat)
import UnpackRetainedNewtypeProvider

{-# NOINLINE packed #-}
packed :: Packed -> (Nat, Int, Int, Int)
packed (Packed n text _) = inspectText n text

{-# NOINLINE boxed #-}
boxed :: Boxed -> (Nat, Int, Int, Int)
boxed (Boxed n text _) = inspectText n text

demand :: a -> IO Bool
demand value = do
  result <- try (evaluate value >> pure ()) :: IO (Either ErrorCall ())
  pure $ case result of
    Left _ -> True
    Right () -> False

main :: IO ()
main = do
  print (packed packedSample, boxed boxedSample)
  packedDemand <- demand (Packed 3 (error "strict payload") False)
  boxedDemand <- demand (Boxed 3 (error "strict payload") False)
  print (packedDemand, boxedDemand)
