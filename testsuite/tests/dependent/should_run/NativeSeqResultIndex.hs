{-# LANGUAGE DependentTypes #-}
module Main (main) where

import Control.Exception (ErrorCall (..), evaluate, try)
import NativeSeqResultIndexData (Ix (Token))

data Box (b :: Bool) (x :: Ix b) where
  Box :: Bool -> Box b x

make :: forall (b :: Bool). foreach (v :: Ix b) -> Bool -> Box b v
make _ bit = Box bit

lax, strict :: foreach (b :: Bool) -> foreach (v :: Ix b) -> Box b v
lax b v = make @b v b
strict b v = v `seq` make @b v b

bit :: Box b x -> Bool
bit (Box b) = b

main :: IO ()
main = do
  let bad = error "seq scrutinee" :: Ix True
      token = Token (error "lazy payload") :: Ix True
  laxBit <- evaluate (bit (lax True bad))
  strictBit <- evaluate (bit (strict True token))
  strictBad <- try (evaluate (bit (strict True bad)))
  let forced = case strictBad of
        Left (ErrorCall "seq scrutinee") -> True
        _ -> False
  print (laxBit, strictBit, forced, const True (strict True bad))
